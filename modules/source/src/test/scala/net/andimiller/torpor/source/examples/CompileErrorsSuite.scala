package net.andimiller.torpor.source.examples

import cats.effect.IO
import net.andimiller.torpor.core.Member
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

import scala.compiletime.testing.typeCheckErrors

/** What the compiler says for each kind of mistake. The messages are printed, so that we can judge them. */
final class CompileErrorsSuite extends munit.FunSuite {

  /** One mistake gives one message: one compile error, with one line after its heading. */
  private def check(label: String, errors: List[scala.compiletime.testing.Error], expected: String*): Unit =
    checkAll(label, 1, errors, expected*)

  private def checkAll(
      label: String,
      count: Int,
      errors: List[scala.compiletime.testing.Error],
      expected: String*
  ): Unit = {
    val message = errors.map(_.message).mkString("\n")
    println(s"--- $label\n$message\n")
    expected.foreach(part => assert(message.contains(part), s"expected '$part' in: $message"))
    assertEquals(errors.size, 1, message)
    assertEquals(message.linesIterator.size - 1, count, message)
  }

  test(
    "a domain type for a built-in scalar, with no result binding, does not compile, and the message says what to give"
  ) {
    // PetName has an Encoder. The composition does not look for it.
    check(
      "a domain type for a String field",
      typeCheckErrors("Torpor[IO](Bad.domainLeaf)"),
      "Query.pets (pets).name: the SDL type String is the Scala type String, but the Scala type is PetName",
      "give Binding.result[\"String\", PetName]"
    )
  }

  // ---- a Member is a value that the composition takes ----

  private inline def members(inline code: String): String = typeCheckErrors(code).map(_.message).mkString("\n")

  test("with no Member, a class that is only a member of a union does not compile, and the message says what to give") {
    val message = members("val b = new Library.Backend; Torpor[IO]((Library.Branches(b), Library.Loans(b)))")
    assert(message.contains("cannot tell which member of the SDL type LoanResult"), message)
    assert(message.contains("to the composition, after the sources"), message)
  }

  test("a Member that names a type that the schema does not have does not compile") {
    val message = members(
      """val b = new Library.Backend
         Torpor[IO]((Library.Branches(b), Library.Loans(b)), Member["Lone", Library.OnLoan], Member["NotHeld", Library.Missing])"""
    )
    assert(message.contains("""Member["Lone", OnLoan]: the schema has no object type Lone"""), message)
  }

  test("a Member that names a type that is not a member of the union does not compile") {
    val message = members(
      """val b = new Library.Backend
         Torpor[IO]((Library.Branches(b), Library.Loans(b)), Member["Book", Library.OnLoan], Member["NotHeld", Library.Missing])"""
    )
    assert(message.contains("""Member["Book", OnLoan]: Book is not a member of LoanResult (Loan, NotHeld)"""), message)
    // one message for this mistake: not also "cannot tell which member"
    assert(!message.contains("cannot tell which member"), message)
  }

  test("a Member for a class that no resolver returns as a union or an interface does not compile") {
    val message = members(
      """val b = new Library.Backend
         Torpor[IO]((Library.Branches(b), Library.Loans(b)), Member["Loan", Library.OnLoan], Member["NotHeld", Library.Missing], Member["Book", String])"""
    )
    assert(
      message.contains("""Member["Book", String]: no resolver returns String as a union or an interface"""),
      message
    )
  }

  test("a class is one member only") {
    val message = members(
      """val b = new Library.Backend
         Torpor[IO]((Library.Branches(b), Library.Loans(b)), Member["Loan", Library.OnLoan], Member["NotHeld", Library.OnLoan], Member["NotHeld", Library.Missing])"""
    )
    assert(message.contains("a class is one member only"), message)
  }

  test("the good sources compile") {
    assertEquals(typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersGood))").map(_.message), Nil)
  }

  test("each mistake is a compile error that names the field and the Scala type") {
    check(
      "a field with a different name",
      typeCheckErrors("Torpor[IO]((Bad.wrongName, Bad.ownersGood))"),
      "has no field `name`",
      "WrongName"
    )
    check(
      "an Option for a non-null field",
      typeCheckErrors("Torpor[IO]((Bad.wrongNull, Bad.ownersGood))"),
      "String! is non-null",
      "Option[String]"
    )
    check(
      "one value for a list field",
      typeCheckErrors("Torpor[IO]((Bad.wrongList, Bad.ownersGood))"),
      "is a list"
    )
    check(
      "a wrong leaf type",
      typeCheckErrors("Torpor[IO]((Bad.wrongLeaf, Bad.ownersGood))"),
      "the SDL type String is the Scala type String, but the Scala type is Int"
    )
    check(
      "a collection for a leaf",
      typeCheckErrors("Torpor[IO]((Bad.listForLeaf, Bad.ownersGood))"),
      "the SDL type String is the Scala type String, but the Scala type is List[String]"
    )
    check(
      "one value for a list result",
      typeCheckErrors("Torpor[IO]((Bad.notAList, Bad.ownersGood))"),
      "[Pet!] is a list"
    )
    check(
      "a type that is not a case class",
      typeCheckErrors("Torpor[IO]((Bad.notACaseClass, Bad.ownersGood))"),
      "not a case class"
    )
    check(
      "a field with no resolver",
      typeCheckErrors("Torpor[IO]((Bad.noResolver, Bad.ownersGood))"),
      "no resolver for Query.pets"
    )
    check(
      "a parent of the wrong type",
      typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersWrongLink))"),
      "reads its parent as Owner",
      "Pet values are Pet"
    )
    check("a source is missing", typeCheckErrors("Torpor[IO](Bad.ownersGood)"), "cannot extend type 'Pet'")
    check(
      "two sources define one type",
      typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersGood, Bad.clashSource))"),
      "defined twice"
    )
    check(
      "two members of a union are one class",
      typeCheckErrors("Torpor[IO](Bad.sameClassInUnion)"),
      "cannot tell IntBox from TextBox",
      "the same class Wrapper"
    )
    check(
      "a durable server with no codec",
      typeCheckErrors("Torpor.durable[IO](Bad.noCodec)"),
      "needs an io.circe.Encoder and Decoder",
      "List[NoCodec]"
    )
    check(
      "a resolver in a source that does not declare its field",
      typeCheckErrors("Torpor[IO]((Bad.noResolver, Bad.wrongSource))"),
      "source 'other' resolves Query.pets, but source 'pets' declares that field"
    )
  }

  test("a private member does not hold a field, so the class does not fit") {
    check(
      "a private member with the name of a field",
      typeCheckErrors("Torpor[IO]((Bad.hiddenName, Bad.ownersGood))"),
      "HiddenName has no field `name`"
    )
  }

  test(
    "a resolver for a field that the resolver of an interface serves does not compile, and says which one serves it"
  ) {
    check(
      "a second resolver for a field that an interface's resolver serves",
      typeCheckErrors("Torpor[IO](Bad.servedTwice)"),
      "source 'labels' resolves Tagged.label, which the resolver of Labelled.label serves"
    )
  }

  test("two mistakes give two messages, in one compile error") {
    checkAll(
      "a class that does not fit, and a result that does not fit",
      2,
      typeCheckErrors("Torpor[IO]((Bad.twoMistakes, Bad.ownersTwo))"),
      "WrongName has no field `name`",
      "Pet.owner (owners): Int is not a case class"
    )
  }
}
