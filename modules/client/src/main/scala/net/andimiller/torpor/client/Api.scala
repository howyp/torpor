package net.andimiller.torpor.client

import io.circe.{Decoder, DecodingFailure, Json}
import net.andimiller.torpor.core.{Binding, Bindings, TypeBinding, Value}

import scala.quoted.*

/** A GraphQL API as its caller sees it: the schema, and the bindings that say which Scala type each scalar and enum is.
  *
  * {{{
  * val petshop = Api
  *   .binds(
  *     shared,                               // the Bindings that the server takes too
  *     ClientBinding.field["Pet.id", PetId]  // one field of a response
  *   )
  *   .definition(PetshopSchema.sdl)          // the schema as a literal or an inline val
  *
  * val pets = petshop.operation("query Pets($first: Int) { pets(first: $first) { id name } }")
  * }}}
  *
  * With no binding, `Int` is `Int`, `Float` is `Double`, `String` and `ID` are `String`, and an enum is the union of
  * its values as literals. A custom scalar must have a binding. For JSON as it is, give `Binding.scalar["Json",
  * io.circe.Json]`.
  *
  * The schema and the bindings are part of this value's type, which is where `operation` reads them from. So nothing
  * has to be in scope where an operation is stated but the `Api` itself.
  */
final class Api[Sdl <: String, Bound <: Tuple] private[client] (bindings: List[Any]) {

  /** Called by code that the macros generate; not part of the API. The decoder of each binding, by its name. */
  val decoders: Map[String, Decoder[?]] = bindings.map {
    case field: ClientBinding[?, ?] => field.name -> field.decoder
    case binding: TypeBinding[?, ?] =>
      binding.name -> Decoder.instance { cursor =>
        binding.read(Value.fromJson(cursor.value)).left.map(DecodingFailure(_, cursor.history))
      }
    case other                      => throw new IllegalArgumentException(s"not a client binding: $other")
  }.toMap

  /** Called by code that the macros generate; not part of the API. The writer of each shared binding, by its name. */
  val writers: Map[String, Any => Json] = bindings.collect { case binding: TypeBinding[?, ?] =>
    binding.name -> binding.write.asInstanceOf[Any => Json]
  }.toMap

  /** An operation typed from the schema: see [[TypedOperation]]. Its response is a [[Record]] with a member for each
    * field the document selects, and its variables are given by name.
    */
  transparent inline def operation(inline document: String): TypedOperation[?, ?, ?, ?] =
    ${ TypedMacro.typed[Sdl, Bound]('this, 'document) }

  override def toString: String = decoders.keys.toList.sorted.mkString("Api(", ", ", ")")
}

object Api {

  /** The API whose schema is the given SDL, with no bindings. */
  transparent inline def definition(inline text: String): Api[?, EmptyTuple] =
    ${ ApiMacro.define[EmptyTuple]('{ ApiBuilder.of[EmptyTuple](Nil) }, 'text) }

  /** The bindings of the API: each `Binding` that the client shares with the server, a `Bindings` value of them, and
    * each [[ClientBinding]]. A `Bindings` value with a `ServerBinding` in it is for a server, and does not compile
    * here.
    */
  transparent inline def binds(inline bindings: (Binding[?, ?] | Bindings[?] | ClientBinding[?, ?])*): ApiBuilder[?] =
    ${ ApiMacro.binds('bindings) }

  /** Called by code that the macros generate; not part of the API. */
  def of[Sdl <: String, Bound <: Tuple](bindings: List[Any]): Api[Sdl, Bound] = new Api(bindings)

  /** Called by code that the macros generate; not part of the API. */
  def flatten(items: List[Any]): List[Any] = items.flatMap {
    case group: Bindings[?] => group.all
    case other              => List(other)
  }
}

/** An API before it has its schema: what `Api.binds` gives. */
final class ApiBuilder[Bound <: Tuple] private[client] (
    /** Not part of the API: the generated code reads it. */
    val bindings: List[Any]
) {

  /** The SDL of the API, as a literal or an `inline val`. A schema that does not parse, a type that it defines twice,
    * and a binding that does not fit the schema do not compile.
    */
  transparent inline def definition(inline text: String): Api[?, Bound] =
    ${ ApiMacro.define[Bound]('this, 'text) }
}

object ApiBuilder {

  /** Called by code that the macros generate; not part of the API. */
  def of[Bound <: Tuple](bindings: List[Any]): ApiBuilder[Bound] = new ApiBuilder(bindings)
}

private[client] object ApiMacro {

  def binds(
      bindings: Expr[Seq[Binding[?, ?] | Bindings[?] | ClientBinding[?, ?]]]
  )(using Quotes): Expr[ApiBuilder[?]] = {
    import quotes.reflect.*
    val items = bindings match {
      case Varargs(items) => items.toList
      case _              => report.errorAndAbort("give the bindings one by one", bindings)
    }
    val types = items.flatMap(item => MacroSupport.bindingTypes(item.asTerm.tpe.widen))
    MacroSupport.tupleOf(types).asType match {
      case '[bound] =>
        '{ ApiBuilder.of[bound & Tuple](Api.flatten(List(${ Varargs(items) }*))) }
    }
  }

  def define[Bound <: Tuple: Type](builder: Expr[ApiBuilder[Bound]], text: Expr[String])(using
      Quotes
  ): Expr[Api[?, Bound]] = {
    import quotes.reflect.*
    val sdl    = MacroSupport.schemaText(text)
    val schema = MacroSupport.schemaInSdl(sdl)
    MacroSupport.checkBindings[Bound](schema) match {
      case Nil      => ()
      case problems => report.errorAndAbort(problems.mkString("\n"), text)
    }
    ConstantType(StringConstant(sdl)).asType match {
      case '[s] => '{ Api.of[s & String, Bound]($builder.bindings) }
    }
  }
}
