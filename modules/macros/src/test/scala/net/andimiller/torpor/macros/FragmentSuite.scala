package net.andimiller.torpor.macros

import net.andimiller.torpor.core.{Arguments, Binding}

import scala.compiletime.testing.typeCheckErrors

object FragmentFixtures {

  enum Colour { case RED, BLUE }

  // the fragment declares `Colour`, so it binds it
  val things = schema
    .binds(Binding.enumeration["Colour", Colour])
    .definition("""
    enum Colour { RED BLUE }
    enum Mood { HAPPY SAD }
    input Range { from: Int = 0 to: Int }
    input Unused { note: String limit: Int! = 3 }
    type Thing { size: Int! }
    extend type Query {
      things(first: Int! = 10, last: Int = 5, size: Range, colour: Colour, mood: Mood!): [Thing!]!
      thing(id: ID!): Thing
    }
    """)

  val common = schema.definition("""
    input Paging { first: Int after: String }
    enum Order { ASC DESC }
    """)

  // `$common` adds no SDL: it makes the types of `common` known to this fragment
  val users = schema
    .uses(common)
    .definition("""
    type User { name: String! }
    extend type Query { users(page: Paging, order: Order!): [User!]! }
    """)

  // `Shape` is declared nowhere. `Drawing.shapes` is not a field that this fragment must resolve, so it compiles.
  val declares = schema.definition("""
    interface Drawing { shapes(of: Shape): [String!]! }
    type Query { version: String }
    """)
}

/** What the type of a fragment has, and what it rejects. */
final class FragmentSuite extends munit.FunSuite {
  import FragmentFixtures.*

  private inline def compiles(inline code: String): Unit = assertEquals(typeCheckErrors(code).map(_.message), Nil)

  test("the fragment holds its SDL text") {
    assert(things.text.contains("extend type Query"))
    assert(users.text.contains("type User"))
  }

  test("a field is a coordinate, and a field that the SDL does not declare does not compile") {
    assertEquals(things.Query.things.render, "Query.things")
    assertEquals(things.Thing.size.render, "Thing.size")
    assert(typeCheckErrors("FragmentFixtures.things.Query.nope").nonEmpty)
    assert(typeCheckErrors("FragmentFixtures.things.Nope.size").nonEmpty)
  }

  test("an object type is a type: the type of its member") {
    val query: things.Query = things.Query
    assertEquals(query.thing.render, "Query.thing")
  }

  test("a field that is bound to a val names the type of its arguments") {
    val field = things.Query.things
    compiles("val f = FragmentFixtures.things.Query.things; def g(args: f.Args): Option[Int] = args.last")
    assert(typeCheckErrors("val f = FragmentFixtures.things.Query.things; def g(args: f.Args) = args.nope").nonEmpty)
    assertEquals(field.render, "Query.things")
  }

  test("a non-null argument with a default is not an Option; a nullable one is") {
    compiles("val f = FragmentFixtures.things.Query.things; def g(args: f.Args): Int = args.first")
    compiles("val f = FragmentFixtures.things.Query.things; def g(args: f.Args): Option[Int] = args.last")
    compiles("def g(unused: FragmentFixtures.things.Unused): Int = unused.limit")
  }

  test("every input object and enum has a named type, also one that no argument uses") {
    compiles("def g(range: FragmentFixtures.things.Range): Option[Int] = range.to")
    compiles("def g(unused: FragmentFixtures.things.Unused): Option[String] = unused.note")
    assert(typeCheckErrors("def g(range: FragmentFixtures.things.Range) = range.nope").nonEmpty)
    compiles("""val mood: FragmentFixtures.things.Mood = "HAPPY" """)
    assert(typeCheckErrors("""val mood: FragmentFixtures.things.Mood = "ANGRY" """).nonEmpty)
  }

  test("an enum with a binding is the Scala enum, as a named type and in the arguments") {
    compiles("summon[FragmentFixtures.things.Colour =:= FragmentFixtures.Colour]")
    compiles(
      "val f = FragmentFixtures.things.Query.things; def g(args: f.Args): Option[FragmentFixtures.Colour] = args.colour"
    )
  }

  test("an enum with no binding is a union of its values") {
    compiles("""val f = FragmentFixtures.things.Query.things; def g(args: f.Args): "HAPPY" | "SAD" = args.mood""")
  }

  test("a fragment that names another fragment holds only its own SDL") {
    assert(users.text.contains("type User"))
    assert(!users.text.contains("Paging {"))
    assert(!users.text.contains("$"))
  }

  test("without the other fragment, a field that the fragment must resolve does not compile") {
    val errors = typeCheckErrors(
      """schema.definition("type User { name: String! } extend type Query { users(page: Paging, order: Order!): [User!]! }")"""
    ).map(_.message)
    assert(errors.exists(_.contains("Query.users has an argument of the type Paging")), errors)
    assert(errors.exists(_.contains("Query.users has an argument of the type Order")), errors)
  }

  test("an unknown type in a field that the fragment only declares is a type that nothing can read") {
    compiles(
      """val f = FragmentFixtures.declares.Drawing.shapes; def g(args: f.Args): Option[Arguments.Unknown["Shape"]] = args.of"""
    )
  }

  test("a fragment that names another fragment reads its input objects and enums as types") {
    compiles(
      "val f = FragmentFixtures.users.Query.users; def g(args: f.Args): Option[Int] = args.page.flatMap(_.first)"
    )
    compiles("""val f = FragmentFixtures.users.Query.users; def g(args: f.Args): "ASC" | "DESC" = args.order""")
    compiles("def g(page: FragmentFixtures.users.Paging): Option[String] = page.after")
    compiles("""val order: FragmentFixtures.users.Order = "DESC" """)
  }

  test("SDL that is not valid does not compile, and a value that is not a fragment does not compile") {
    assert(typeCheckErrors("""schema.definition("type Thing { size: ")""").nonEmpty)
    assert(
      typeCheckErrors("""val n = "type T { size: Int }"; schema.definition(n)""").exists(_.message.contains("literal"))
    )
    assert(typeCheckErrors("""schema.definition("query { things }")""").nonEmpty)
    assert(typeCheckErrors("""schema.uses("x").definition("type T { size: Int }")""").nonEmpty)
    assert(typeCheckErrors("""schema.binds("x").definition("type T { size: Int }")""").nonEmpty)
  }

  test("the margin is removed only where the text has .stripMargin") {
    val margin = schema.definition("""type A { x: Int }
      |type B { x: Int }
      |""".stripMargin)
    assertEquals(margin.text, "type A { x: Int }\ntype B { x: Int }\n")

    // a `|` at the start of a line is SDL: the first member of a union, or a line of a description
    val union = schema.definition("""
      type A { x: Int }
      type B { x: Int }
      union Either =
        | A
        | B
      """)
    assert(union.text.contains("| A"), union.text)
  }
}
