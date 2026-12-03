package net.andimiller.torpor.core

import scala.quoted.*

/** Says that the Scala class `A` is the SDL object type `Name`: `ObjectType["Loan", OnLoan]`.
  *
  * Where the type of a field is a union or an interface, the response says which member each value is. Torpor does not
  * use the name of a class for this: each class that a resolver returns there needs an `ObjectType`. Where the type of
  * a field is an object type, a class needs none, because the composition checks its fields against that type.
  *
  * Write it in the file that defines `A`, and give it to the composition after the sources, by itself or in a tuple:
  *
  * {{{
  * val lending = (ObjectType["Loan", OnLoan], ObjectType["Reservation", OnHold])
  *
  * Torpor[IO]((loans, books), lending)
  * }}}
  *
  * It holds nothing at runtime. `Shape` is a digest of the file that defines `A`, so each change to the class changes
  * the type of the value, and the compiler checks the composition, which names it, again.
  */
final class ObjectType[Name <: String, A] private[core] () {
  type Shape <: String
}

object ObjectType {

  /** The Scala class `A` is the SDL object type `Name`. Write it in the file that defines `A`. */
  transparent inline def apply[Name <: String, A]: ObjectType[Name, A] = ${ applyMacro[Name, A] }

  /** The sealed type `A` is the SDL union or interface `Name`, and each case class of `A` is the member of the same
    * name: `ObjectType.sealedTrait["Lending", LendingState]`. For a case whose name is not the name of its member, give
    * `ObjectType["<member>", TheCase]` too. Write it in the file that defines `A`, where Scala also requires its cases.
    */
  transparent inline def sealedTrait[Name <: String, A]: SealedTrait[Name, A] = ${ sealedTraitMacro[Name, A] }

  /** What `ObjectType.sealedTrait` gives. `Shape` is a digest of the file that defines the sealed type and its cases.
    */
  final class SealedTrait[Name <: String, A] private[core] () {
    type Shape <: String
  }

  /** Called by code that `ObjectType` generates; not part of the API. */
  def of[Name <: String, A]: ObjectType[Name, A] = new ObjectType[Name, A]()

  /** Called by code that `ObjectType.sealedTrait` generates; not part of the API. */
  def sealedOf[Name <: String, A]: SealedTrait[Name, A] = new SealedTrait[Name, A]()

  def applyMacro[Name <: String: Type, A: Type](using Quotes): Expr[ObjectType[Name, A]] = {
    import quotes.reflect.*
    val name = literalName[Name]("ObjectType[\"Pet\", Pet]")
    ObjectShape.inFileOf(
      TypeRepr.of[A],
      s"ObjectType[\"$name\", ${TypeRepr.of[A].show(using Printer.TypeReprShortCode)}]"
    )
    withDigest[ObjectType[?, ?], Name, A]('{ ObjectType.of[Name, A] }).asExprOf[ObjectType[Name, A]]
  }

  def sealedTraitMacro[Name <: String: Type, A: Type](using Quotes): Expr[SealedTrait[Name, A]] = {
    import quotes.reflect.*
    val name                                = literalName[Name]("ObjectType.sealedTrait[\"Lending\", LendingState]")
    val symbol                              = TypeRepr.of[A].typeSymbol
    if (!symbol.flags.is(Flags.Sealed) || symbol.flags.is(Flags.Case))
      report.errorAndAbort(
        s"ObjectType.sealedTrait is for a sealed trait or a sealed abstract class; ${symbol.name} is not one"
      )
    ObjectShape.inFileOf(TypeRepr.of[A], s"ObjectType.sealedTrait[\"$name\", ${symbol.name}]")
    // the case classes of the sealed type, and of each sealed type inside it
    def cases(parent: Symbol): List[Symbol] = parent.children.flatMap { child =>
      if (child.flags.is(Flags.Sealed) && !child.flags.is(Flags.Case)) cases(child) else List(child)
    }
    val all                                 = cases(symbol)
    if (all.isEmpty) report.errorAndAbort(s"${symbol.name} has no case classes")
    all.foreach { child =>
      if (!child.flags.is(Flags.Case) || child.flags.is(Flags.Module))
        report.errorAndAbort(s"ObjectType.sealedTrait is for case classes; ${child.name} is not a case class")
      if (child.primaryConstructor.paramSymss.exists(_.exists(_.isTypeParam)))
        report.errorAndAbort(s"${child.name} has type parameters: give an ObjectType for each of its types")
    }
    withDigest[SealedTrait[?, ?], Name, A]('{ ObjectType.sealedOf[Name, A] }).asExprOf[SealedTrait[Name, A]]
  }

  private def literalName[Name: Type](example: String)(using Quotes): String = {
    import quotes.reflect.*
    TypeRepr.of[Name] match {
      case ConstantType(StringConstant(value)) => value
      case other                               =>
        report.errorAndAbort(s"the name of the SDL type must be a string literal, such as $example; got ${other.show}")
    }
  }

  /** `value`, typed as `C[Name, A] { type Shape = "<digest>" }`. */
  private def withDigest[C: Type, Name: Type, A: Type](value: Expr[Any])(using Quotes): Expr[Any] = {
    import quotes.reflect.*
    val digest = ConstantType(StringConstant(ObjectShape.digest))
    val typed  = TypeRepr.of[C].typeSymbol.typeRef.appliedTo(List(TypeRepr.of[Name], TypeRepr.of[A]))
    Refinement(typed, "Shape", TypeBounds(digest, digest)).asType match {
      case '[r] => '{ $value.asInstanceOf[r] }
    }
  }
}

/** What an [[ObjectType]] records about its class, and where it can be written. */
private[core] object ObjectShape {

  /** A digest of the source code of the file that has the `ObjectType`, which is the file that defines the class. Any
    * change to the class, or to a class in that file that it extends, changes the digest. It reads no types: a type of
    * the class would make the `ObjectType` depend on each fragment that declares a type of one of its fields.
    */
  def digest(using Quotes): String = {
    import quotes.reflect.*
    val text = Position.ofMacroExpansion.sourceFile.content.getOrElse(Position.ofMacroExpansion.sourceFile.path)
    java.security.MessageDigest
      .getInstance("SHA-256")
      .digest(text.getBytes("UTF-8"))
      .take(8)
      .map("%02x".format(_))
      .mkString
  }

  /** Aborts unless the macro is expanded in the file that defines the class, for a class of the same source set: the
    * same `<module>/src/<main or test>` folder. Only that file is compiled again each time the class changes. A class
    * of another module or of a library changes only with that module or library, so its `ObjectType` can be anywhere.
    */
  def inFileOf(using Quotes)(tpe: quotes.reflect.TypeRepr, written: String): Unit = {
    import quotes.reflect.*
    val here                                = Position.ofMacroExpansion.sourceFile.path
    // the folder of the source set: `modules/core/src/main`, from a path that the compiler gives as it read it, which
    // is relative to the build for a class that an earlier compilation made
    def sourceSet(path: String): Option[String] = {
      val at = path.indexOf("/src/")
      Option.when(at >= 0)(path.substring(0, path.indexOf('/', at + 5) max (at + 5)))
    }
    def same(a: String, b: String): Boolean = a == b || a.endsWith("/" + b) || b.endsWith("/" + a)
    tpe.typeSymbol.pos.map(_.sourceFile.path).foreach { defined =>
      val sameSourceSet = sourceSet(here).zip(sourceSet(defined)).exists(same.tupled)
      if (sameSourceSet && !same(here, defined))
        report.errorAndAbort(
          s"write $written in the file that defines ${tpe.typeSymbol.name} ($defined), so that each change to the class compiles it again"
        )
    }
  }
}
