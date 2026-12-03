package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.core.ObjectType
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Planner, Source, Torpor, resolver}

object LimitsFixture {

  final case class A(id: String, name: String)
  final case class B(id: String, name: String)
  final case class C(id: String, name: String)

  val nodeObjects =
    (ObjectType["A", A], ObjectType["B", B], ObjectType["C", C])

  // `id` and `name` are in the value of each implementer. `children` is a resolver on each implementer, so it is
  // planned once for each.
  val nodesSdl = schema.definition("""
    interface Node { id: ID! name: String! children: [Node!]! }
    type A implements Node { id: ID! name: String! }
    type B implements Node { id: ID! name: String! }
    type C implements Node { id: ID! name: String! }
    extend type A { children: [Node!]! }
    extend type B { children: [Node!]! }
    extend type C { children: [Node!]! }
    extend type Query { nodes: [Node!]! }
    """)

  private def none(keys: NonEmptyList[String]) = IO.pure(keys.toList.map(_ -> List.empty[A | B | C]).toMap)

  val nodes: Torpor[IO] = Torpor[IO](
    Tuple1(
      Source[IO]("nodes", nodesSdl)(
        (
          resolver.root[IO](nodesSdl.Query.nodes)(_ => IO.pure(List[A | B | C](A("a", "A"), B("b", "B")))),
          resolver
            .field[IO](nodesSdl.A.children)
            .key((a: A) => a.id)
            .batch((_, keys: NonEmptyList[String]) => none(keys)),
          resolver
            .field[IO](nodesSdl.B.children)
            .key((b: B) => b.id)
            .batch((_, keys: NonEmptyList[String]) => none(keys)),
          resolver
            .field[IO](nodesSdl.C.children)
            .key((c: C) => c.id)
            .batch((_, keys: NonEmptyList[String]) => none(keys))
        )
      )
    ),
    nodeObjects
  )

  val petsSdl = schema.definition("""
    type Pet { id: ID! name: String! }
    extend type Query { pets(first: Int = 20): [Pet!]! pet(id: ID!): Pet }
    """)

  val ownersSdl = schema.definition("""
    type Owner { id: ID! name: String! }
    extend type Pet { owner: Owner! }
    """)

  final case class Pet(id: String, name: String, ownerId: String)
  final case class Owner(id: String, name: String)

  val rex = Pet("p1", "Rex", "o1")

  val torpor: Torpor[IO] = Torpor[IO](
    (
      Source[IO]("pets", petsSdl)(
        (
          resolver.root[IO](petsSdl.Query.pets)(_ => IO.pure(List(rex))),
          resolver.root[IO](petsSdl.Query.pet)(args => IO.pure(Option.when(args.id == rex.id)(rex)))
        )
      ),
      Source[IO]("owners", ownersSdl)(
        resolver
          .field[IO](ownersSdl.Pet.owner)
          .key((pet: Pet) => pet.ownerId)
          .batch((_, keys: NonEmptyList[String]) => IO.pure(keys.toList.map(id => id -> Owner(id, "Ada")).toMap))
      )
    )
  )
}

/** The limits, and the operation name, on the request path. */
final class LimitsSuite extends munit.CatsEffectSuite {
  import LimitsFixture.*

  private val nested = "{ pets { name owner { name } } }"

  test("a query within the depth limit runs") {
    Run(torpor.withLimits(Planner.Limits(maxDepth = 3)), nested).map { response =>
      assertEquals(
        response.data.hcursor.downField("pets").downArray.downField("owner").get[String]("name").toOption,
        Some("Ada")
      )
    }
  }

  test("a query deeper than maxDepth is refused") {
    torpor.withLimits(Planner.Limits(maxDepth = 2)).query(nested) match {
      case Right(_)    => fail("expected a depth error")
      case Left(error) =>
        val message = error.render.mkString("\n")
        assert(message.contains("query depth 3 exceeds maxDepth 2"), message)
        assert(message.contains("limit exceeded"), message)
    }
  }

  test("depth counts the fields that a parent value holds, not only the batch calls") {
    torpor.plan(nested) match {
      case Left(error) => fail(error.render.mkString("\n"))
      case Right(plan) =>
        assertEquals(plan.levels, 2)
        assertEquals(plan.depth, 3)
        assertEquals(plan.fieldCount, 4)
    }
  }

  test("a query with too many fields is refused") {
    torpor.withLimits(Planner.Limits(maxFields = 3)).query(nested) match {
      case Right(_)    => fail("expected a field-count error")
      case Left(error) => assert(error.render.exists(_.contains("more than 3 fields")), error.render.mkString("\n"))
    }
  }

  test("the limits do not change the server that they come from") {
    val limited = torpor.withLimits(Planner.Limits(maxDepth = 1))
    assert(limited.query(nested).isLeft)
    assert(torpor.query(nested).isRight)
  }

  private val two = """
    query Names { pets { name } }
    query Owners { pets { owner { name } } }
    """

  test("the schema is built one time: a server with limits has the schema of the server that it comes from") {
    val limited = torpor.withLimits(Planner.Limits(maxDepth = 1))
    assert(limited.schema eq torpor.schema)
  }

  test("the operation name picks one operation of a document") {
    torpor.query(two, operationName = Some("Owners")) match {
      case Left(error)     => fail(error.render.mkString("\n"))
      case Right(response) =>
        response.map { r =>
          val pet = r.data.hcursor.downField("pets").downArray
          assertEquals(pet.downField("owner").get[String]("name").toOption, Some("Ada"))
          assert(pet.downField("name").failed)
        }
    }
  }

  test("a document with two operations and no operation name is refused") {
    assert(torpor.query(two).isLeft)
  }

  test("an operation name that the document does not have is refused") {
    assert(torpor.query(two, operationName = Some("Nope")).isLeft)
  }

  // ---- introspection has the errors of each other request ----

  private val typeByName = "query($name: String!) { __type(name: $name) { name } }"

  test("introspection reads a variable") {
    import net.andimiller.torpor.core.Value
    torpor.query(typeByName, None, Map("name" -> Value.StringValue("Pet"))) match {
      case Left(error)     => fail(error.render.mkString("; "))
      case Right(response) =>
        response.map { answer =>
          assertEquals(answer.data.hcursor.downField("__type").get[String]("name").toOption, Some("Pet"))
          assertEquals(answer.errors.toList, Nil)
        }
    }
  }

  test("introspection with a variable that has no value is refused, and does not throw") {
    torpor.query(typeByName) match {
      case Left(error) => assert(error.render.exists(_.contains("invalid value")), error.render)
      case Right(_)    => fail("the request was accepted")
    }
  }

  // ---- an interface does not make a query larger than it is written ----

  test("a field of an interface that each implementer holds in its value counts one time") {
    nodes.plan("{ nodes { id name } }") match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(plan) => assertEquals(plan.fieldCount, 3)
    }
    Run(nodes, "{ nodes { __typename id name } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(
        response.data.hcursor.downField("nodes").values.toList.flatten.flatMap(_.hcursor.get[String]("name").toOption),
        List("A", "B")
      )
    }
  }

  test("the planner stops at maxFields, where each level of a query is planned once for each implementer") {
    // 12 levels over 3 implementers is more than 500 000 fields with no limit
    val deep = "{ nodes " + "{ children " * 12 + "{ id }" + " }" * 12 + " }"
    nodes.withLimits(Planner.Limits(maxFields = 100)).query(deep) match {
      case Right(_)    => fail("expected a field-count error")
      case Left(error) => assert(error.render.exists(_.contains("more than 100 fields")), error.render.mkString("\n"))
    }
  }
}
