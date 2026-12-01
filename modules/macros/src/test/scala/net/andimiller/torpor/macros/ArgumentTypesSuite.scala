package net.andimiller.torpor.macros

import io.circe.Json
import net.andimiller.torpor.core.{Argument, Arguments, Binding, FieldCoordinate, Value}

import java.time.LocalDate

object BoundIds {

  val pets =
    schema
      .binds(Binding.scalar["ID", Long], Binding.scalar["Date", LocalDate])
      .definition("""enum Species { DOG CAT }
            |input Range { from: Int! to: Int }
            |scalar Date
            |type Pet { id: ID! }
            |extend type Query {
            |  pets(ids: [ID!], species: Species, range: Range, born: Date, first: Int = 10, name: String!): [Pet!]!
            |}
            |""".stripMargin)

  type PetsArgs = Arguments {
    val ids: Option[List[Long]]
    val species: Option["DOG" | "CAT"]
    val range: Option[Arguments { val from: Int; val to: Option[Int] }]
    val born: Option[LocalDate]
    val first: Option[Int]
    val name: String
  }
}

object UnboundIds {
  val pets = schema.definition("""type Pet { id: ID! }
                     |extend type Query { pet(id: ID!): Pet }
                     |""".stripMargin)
}

/** The type of a field's arguments, and how the fragment reads them from the values of a plan. */
class ArgumentTypesSuite extends munit.FunSuite {
  import BoundIds.PetsArgs

  private def read(fields: (String, Value)*): Either[String, PetsArgs] =
    BoundIds.pets
      .readArguments(FieldCoordinate("Query", "pets"), fields.toList.map((name, value) => Argument(name, value)))
      .map(_.asInstanceOf[PetsArgs])

  test("arguments are typed from the SDL: nullable, lists, enums, input objects, defaults, bound scalars") {
    val typed: FieldCoordinate.Of["Query", "pets", PetsArgs, "Pet"] = BoundIds.pets.Query.pets
    assertEquals(typed, FieldCoordinate("Query", "pets"))
  }

  test("ID is a String when no binding binds it") {
    val typed: FieldCoordinate.Of["Query", "pet", Arguments { val id: String }, "Pet"] = UnboundIds.pets.Query.pet
    assertEquals(typed, FieldCoordinate("Query", "pet"))
  }

  test("a field without arguments has an empty Arguments") {
    val typed: FieldCoordinate.Of["Pet", "id", Arguments, "ID"] = BoundIds.pets.Pet.id
    assertEquals(typed, FieldCoordinate("Pet", "id"))
  }

  test("the fragment reads every member, and an absent nullable argument is None") {
    val args = read(
      "ids"     -> Value.ListValue(List(Value.IntValue(1), Value.IntValue(2))),
      "species" -> Value.EnumValue("CAT"),
      "range"   -> Value.ObjectValue(List("from" -> Value.IntValue(1))),
      "born"    -> Value.StringValue("2024-02-29"),
      "name"    -> Value.StringValue("Rex")
    ).fold(fail(_), identity)
    assertEquals(args.ids, Some(List(1L, 2L)))
    assertEquals[Option[String], Option[String]](args.species, Some("CAT"))
    assertEquals(args.range.map(r => (r.from, r.to)), Some((1, None)))
    assertEquals(args.born, Some(LocalDate.of(2024, 2, 29)))
    assertEquals(args.first, None)
    assertEquals(args.name, "Rex")
  }

  test("an enum value that the SDL does not declare is refused") {
    assert(read("species" -> Value.EnumValue("FISH"), "name" -> Value.StringValue("Rex")).isLeft)
  }

  test("a missing non-null argument is refused") {
    assert(read("species" -> Value.EnumValue("CAT")).isLeft)
  }

  test("a value that a binding refuses names its argument") {
    val refused = read("born" -> Value.StringValue("yesterday"), "name" -> Value.StringValue("Rex"))
    assert(refused.left.exists(_.startsWith("born: ")), refused.toString)
  }

  test("an argument that the SDL does not declare is a compile error") {
    assert(compileErrors("(??? : PetsArgs).nope").contains("nope"), compileErrors("(??? : PetsArgs).nope"))
  }
}
