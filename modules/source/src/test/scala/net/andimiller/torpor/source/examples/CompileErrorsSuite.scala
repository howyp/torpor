package net.andimiller.torpor.source.examples

import cats.effect.IO
import net.andimiller.torpor.core.{Binding, ObjectType, ServerBinding}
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
      typeCheckErrors("Torpor[IO](Bad.domainLeaf, Bad.objects)"),
      "Query.pets (pets).name: the SDL type String is the Scala type String, but the Scala type is PetName",
      "give ServerBinding.result[\"String\", PetName]"
    )
  }

  // ---- where an ObjectType is written, and what takes it ----

  private inline def errorsOf(inline code: String): String = typeCheckErrors(code).map(_.message).mkString("\n")

  test("an ObjectType is written in the file that defines its class") {
    val message = errorsOf("ObjectType[\"Square\", Bad.Square]")
    println(s"--- an ObjectType outside the file of its class\n$message\n")
    assert(message.contains("in the file that defines Square"), message)
  }

  test("a fragment does not take an ObjectType") {
    val message = errorsOf(
      """final case class Local(id: String)
         schema.binds(ObjectType["Local", Local]).definition("type Local { id: ID! }")"""
    )
    assert(message.contains("ObjectType"), message)
  }

  test("the composition does not take a Binding") {
    val message = errorsOf("Torpor[IO]((Bad.good, Bad.ownersGood), ServerBinding.result[\"ID\", Long])")
    assert(message.contains("Binding"), message)
  }

  test("the composition takes a tuple of ObjectType values only") {
    val message = errorsOf("Torpor[IO]((Bad.good, Bad.ownersGood), (Bad.objects, ServerBinding.result[\"ID\", Long]))")
    assert(message.contains("the composition takes ObjectType[…] and ObjectType.sealedTrait[…]"), message)
  }

  test("ObjectType.sealedTrait is for a sealed type") {
    val message = errorsOf("ObjectType.sealedTrait[\"Shape\", Bad.Square]")
    assert(message.contains("ObjectType.sealedTrait is for a sealed trait or a sealed abstract class"), message)
  }

  test("a case with another name takes the member that its own ObjectType names") {
    assertEquals(
      typeCheckErrors("Torpor[IO](Bad.shapesOf[Bad.Renamed.S], Bad.Renamed.objectTypes)").map(_.message),
      Nil
    )
  }

  test("the good sources compile, and a class with no ObjectType fits an object type by its fields") {
    assertEquals(typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersGood))").map(_.message), Nil)
  }

  test("each mistake is a compile error that names the field and the Scala type") {
    check(
      "a field with a different name",
      typeCheckErrors("Torpor[IO]((Bad.wrongName, Bad.ownersGood), Bad.objects)"),
      "has no field `name`",
      "WrongName"
    )
    check(
      "an Option for a non-null field",
      typeCheckErrors("Torpor[IO]((Bad.wrongNull, Bad.ownersGood), Bad.objects)"),
      "String! is non-null",
      "Option[String]"
    )
    check(
      "one value for a list field",
      typeCheckErrors("Torpor[IO]((Bad.wrongList, Bad.ownersGood), Bad.objects)"),
      "is a list"
    )
    check(
      "a wrong leaf type",
      typeCheckErrors("Torpor[IO]((Bad.wrongLeaf, Bad.ownersGood), Bad.objects)"),
      "the SDL type String is the Scala type String, but the Scala type is Int"
    )
    check(
      "a collection for a leaf",
      typeCheckErrors("Torpor[IO]((Bad.listForLeaf, Bad.ownersGood), Bad.objects)"),
      "the SDL type String is the Scala type String, but the Scala type is List[String]"
    )
    check(
      "one value for a list result",
      typeCheckErrors("Torpor[IO]((Bad.notAList, Bad.ownersGood), Bad.objects)"),
      "[Pet!] is a list"
    )
    check(
      "a type that is not a case class",
      typeCheckErrors("Torpor[IO]((Bad.notACaseClass, Bad.ownersGood), Bad.objects)"),
      "not a case class"
    )
    check(
      "a field with no resolver",
      typeCheckErrors("Torpor[IO]((Bad.noResolver, Bad.ownersGood), Bad.objects)"),
      "no resolver for Query.pets"
    )
    check(
      "a parent of the wrong type",
      typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersWrongLink), Bad.objects)"),
      "reads its parent as Owner",
      "Pet values are Pet"
    )
    check("a source is missing", typeCheckErrors("Torpor[IO](Bad.ownersGood, Bad.objects)"), "cannot extend type 'Pet'")
    check(
      "two sources define one type",
      typeCheckErrors("Torpor[IO]((Bad.good, Bad.ownersGood, Bad.clashSource), Bad.objects)"),
      "defined twice"
    )
    check(
      "a class with no ObjectType as a value of a union",
      typeCheckErrors("Torpor[IO](Bad.noObjectType, Bad.objects)"),
      "Query.shape (shapes): Square has no ObjectType as a member of the SDL type Shape (Circle, Square)",
      "ObjectType[\"<member>\", Square]"
    )
    check(
      "a class that is an object type that is not a member of the union",
      typeCheckErrors("Torpor[IO](Bad.notAMember, Bad.objects)"),
      "Triangle is the object type Triangle, which is not a member of the SDL type Shape (Circle, Square)"
    )
    check(
      "a class that is two members of one union",
      typeCheckErrors("Torpor[IO](Bad.twoMembers, Bad.objects)"),
      "Ring is the object types Circle and Square, which are all members of the SDL type Shape"
    )
    check(
      "a member of the union with no case in the sealed type",
      typeCheckErrors("Torpor[IO](Bad.shapesOf[Bad.NoCircle.S], Bad.NoCircle.objectType)"),
      "ObjectType.sealedTrait[\"Shape\", S]: the member Circle of Shape has no case in S"
    )
    check(
      "a case of the sealed type that is not a member of the union",
      typeCheckErrors("Torpor[IO](Bad.shapesOf[Bad.WithOval.S], Bad.WithOval.objectType)"),
      "ObjectType.sealedTrait[\"Shape\", S]: the case Oval is not a member of Shape (Circle, Square)",
      "ObjectType[\"<member>\", Oval]"
    )
    check(
      "a sealed type given as a type that is not a union or an interface",
      typeCheckErrors("Torpor[IO](Bad.shapesOf[Bad.NoCircle.S], Bad.NoCircle.notAGroup)"),
      "ObjectType.sealedTrait[\"Square\", S]: the schema has no union or interface Square"
    )
    check(
      "a class that is one object type, returned as another",
      typeCheckErrors("Torpor[IO](Bad.otherType, Bad.objects)"),
      "Query.texts (boxes): Wrapper[Int] is the object type IntBox, but the SDL type here is TextBox"
    )
    check(
      "a durable server with no codec",
      typeCheckErrors("Torpor.durable[IO](Bad.noCodec, Bad.objects)"),
      "needs an io.circe.Encoder and Decoder",
      "List[NoCodec]"
    )
    check(
      "a resolver in a source that does not declare its field",
      typeCheckErrors("Torpor[IO]((Bad.noResolver, Bad.wrongSource), Bad.objects)"),
      "source 'other' resolves Query.pets, but source 'pets' declares that field"
    )
  }

  test("a private member does not hold a field, so the class does not fit") {
    check(
      "a private member with the name of a field",
      typeCheckErrors("Torpor[IO]((Bad.hiddenName, Bad.ownersGood), Bad.objects)"),
      "HiddenName has no field `name`"
    )
  }

  test(
    "a resolver for a field that the resolver of an interface serves does not compile, and says which one serves it"
  ) {
    check(
      "a second resolver for a field that an interface's resolver serves",
      typeCheckErrors("Torpor[IO](Bad.servedTwice, Bad.objects)"),
      "source 'labels' resolves Tagged.label, which the resolver of Labelled.label serves"
    )
  }

  test("two mistakes give two messages, in one compile error") {
    checkAll(
      "a class that does not fit, and a result that does not fit",
      2,
      typeCheckErrors("Torpor[IO]((Bad.twoMistakes, Bad.ownersTwo), Bad.objects)"),
      "WrongName has no field `name`",
      "Pet.owner (owners): Int is not a case class"
    )
  }
}
