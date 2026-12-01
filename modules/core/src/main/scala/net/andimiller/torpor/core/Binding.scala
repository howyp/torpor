package net.andimiller.torpor.core

import io.circe.{Decoder, Encoder, Json}

import scala.compiletime.summonAll
import scala.quoted.*
import scala.deriving.Mirror

/** Says which Scala type an SDL type is, and has the code that reads and writes it. An application puts its bindings in
  * one [[Bindings]] value, and each fragment takes that value:
  *
  * {{{
  * val bindings = Bindings(
  *   Binding.scalar["Date", LocalDate],
  *   Binding.enumeration["Direction", Direction]
  * )
  *
  * val common = schema.binds(bindings).definition("""
  *   scalar Date
  *   enum Direction { ASC DESC }
  *   """)
  * }}}
  *
  * A binding is a value, not a given. It takes its codec one time, where it is written, and each fragment that takes
  * the binding reads and writes the type with that codec.
  */
sealed abstract class Binding[Name <: String, A] private[core] (
    val name: String,
    private[torpor] val read: Value => Either[String, A],
    private[torpor] val write: A => Json
) {

  /** What tells this binding from each other binding of a fragment. It is the name of the SDL type, but for a
    * [[Binding.Result]], because one built-in scalar can have more than one.
    */
  private[torpor] def key: String = name
}

object Binding {

  final class Scalar[Name <: String, A] private[core] (name: String, read: Value => Either[String, A], write: A => Json)
      extends Binding[Name, A](name, read, write)

  final class Enumeration[Name <: String, A] private[core] (
      name: String,
      read: Value => Either[String, A],
      write: A => Json
  ) extends Binding[Name, A](name, read, write)

  final class Input[Name <: String, A] private[core] (name: String, read: Value => Either[String, A])
      extends Binding[Name, A](name, read, _ => Json.Null)

  /** A Scala type that a result field of a built-in scalar can have. `scalaType` is the name of `A`. */
  final class Result[Name <: String, A] private[core] (name: String, scalaType: String, write: A => Json)
      extends Binding[Name, A](name, _ => Left(s"a result binding of $name does not read an argument"), write) {
    override private[torpor] def key: String = Result.key(name, scalaType)
  }

  object Result {

    /** The name of the type member of a fragment that holds a result binding, and the key of the binding. No source
      * code can write this name.
      */
    private[torpor] def key(name: String, scalaType: String): String = s"$name as $scalaType"

    /** Called by the macros of Torpor; not part of the API. The name of a Scala type, the same in each macro. */
    def scalaType(using Quotes)(tpe: quotes.reflect.TypeRepr): String = {
      import quotes.reflect.*
      tpe.dealias.show(using Printer.TypeReprCode)
    }

    /** Called by the macros of Torpor; not part of the API. */
    def keyOf(using Quotes)(name: String, tpe: quotes.reflect.TypeRepr): String = key(name, scalaType(tpe))
  }

  /** A result field of the built-in scalar `Name` can be an `A`, written by the circe `Encoder` of `A`. With no result
    * binding, a result field of a built-in scalar has the Scala type of that scalar: `Int`, `Double`, `String` or
    * `Boolean`. One scalar can have more than one result binding: `Binding.result["ID", PetId]`, `Binding.result["ID",
    * OwnerId]`. A result binding does not change the type of an argument.
    */
  inline def result[Name <: String, A](using name: ValueOf[Name], encoder: Encoder[A]): Result[Name, A] =
    ${ resultMacro[Name, A]('name, 'encoder) }

  def resultMacro[Name <: String: Type, A: Type](name: Expr[ValueOf[Name]], encoder: Expr[Encoder[A]])(using
      Quotes
  ): Expr[Result[Name, A]] = {
    import quotes.reflect.*
    val scalaType = Expr(Result.scalaType(TypeRepr.of[A]))
    '{ Binding.resultOf[Name, A]($name.value, $scalaType, $encoder) }
  }

  /** Called by code that `result` generates; not part of the API. */
  def resultOf[Name <: String, A](name: String, scalaType: String, encoder: Encoder[A]): Result[Name, A] =
    new Result(name, scalaType, encoder.apply)

  /** A custom scalar, an enum or `ID`, read and written by the circe codec of `A`. */
  def scalar[Name <: String, A](using
      name: ValueOf[Name],
      decoder: Decoder[A],
      encoder: Encoder[A]
  ): Scalar[Name, A] =
    new Scalar(name.value, value => decoder.decodeJson(value.toJson).left.map(_.getMessage), encoder.apply)

  /** An input object, read by the circe `Decoder` of `A`. */
  def input[Name <: String, A](using name: ValueOf[Name], decoder: Decoder[A]): Input[Name, A] =
    new Input(name.value, value => decoder.decodeJson(value.toJson).left.map(_.getMessage))

  /** An enum, read and written by the names of the cases of the Scala enum `A`. It needs no codec. The fragment macro
    * checks the names of the cases against the values of the SDL enum.
    */
  inline def enumeration[Name <: String, A](using name: ValueOf[Name], mirror: Mirror.SumOf[A]): Enumeration[Name, A] =
    enumerationOf[Name, A](
      name.value,
      summonAll[Tuple.Map[mirror.MirroredElemTypes, ValueOf]].toList.map(_.asInstanceOf[ValueOf[A]].value)
    )

  /** Called by code that `enumeration` generates; not part of the API. */
  def enumerationOf[Name <: String, A](name: String, cases: List[A]): Enumeration[Name, A] = {
    val byName                                = cases.map(value => value.toString -> value).toMap
    def read(value: Value): Either[String, A] = value match {
      case Value.EnumValue(text)   => byName.get(text).toRight(s"$text is not a value of $name")
      case Value.StringValue(text) => byName.get(text).toRight(s"$text is not a value of $name")
      case other                   => Left(s"expected a value of $name, got $other")
    }
    new Enumeration(name, read, value => Json.fromString(value.toString))
  }
}

/** The bindings of an application, as one value that each fragment takes with `schema.binds(bindings)`. The sources of
  * one server must agree on the binding of each SDL type, and one shared value is how they do.
  */
final class Bindings[T] private (private[torpor] val all: List[Binding[?, ?]])

object Bindings {

  /** `Bindings(Binding.scalar["Date", LocalDate], Binding.enumeration["Direction", Direction])`. */
  def apply[T](bindings: T): Bindings[T] = new Bindings[T](flatten(bindings))

  private[torpor] def flatten(item: Any): List[Binding[?, ?]] = item match {
    case binding: Binding[?, ?] => List(binding)
    case group: Bindings[?]     => group.all
    case tuple: Tuple           => tuple.productIterator.toList.flatMap(flatten)
    case other                  => throw new IllegalArgumentException(s"not a binding: $other")
  }
}
