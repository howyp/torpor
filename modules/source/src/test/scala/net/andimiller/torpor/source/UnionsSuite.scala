package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

object UnionsFixture {

  // the name of each class is the name of its member, so no value carries `__typename`
  sealed trait Expression
  final case class Leaf(value: String)           extends Expression
  final case class And(values: List[Expression]) extends Expression
  final case class Plain(id: String)

  val expression: Expression = And(List(Leaf("a"), Leaf("b")))

  val sdl = schema.definition("""
    type Leaf { value: String! }
    type And { values: [Expression!]! }
    union Expression = Leaf | And
    type Plain { id: ID! }
    extend type Query { expression: Expression, plain: Plain }
    """)

  val expressions: Torpor[IO] = Torpor[IO](
    Source[IO]("expressions", sdl)(
      (
        resolver.root[IO](sdl.Query.expression)(_ => IO.pure(Option(expression))),
        resolver.root[IO](sdl.Query.plain)(_ => IO.pure(Option(Plain("p1"))))
      )
    )
  )

  val extendedSdl = schema.definition("""
    type Leaf { value: String! }
    type And { values: [Expression!]! }
    union Expression = Leaf | And
    extend type And { count: Int! }
    extend type Query { expression: Expression }
    """)

  val extended: Torpor[IO] = Torpor[IO](
    Source[IO]("expressions", extendedSdl)(
      (
        resolver.root[IO](extendedSdl.Query.expression)(_ => IO.pure(Option(expression))),
        resolver
          .field[IO](extendedSdl.And.count)
          .key((and: And) => and.values.size)
          .batch((_, keys: NonEmptyList[Int]) => IO.pure(keys.toList.map(size => size -> size).toMap))
      )
    )
  )

  sealed trait Entry
  final case class File(name: String, size: Int) extends Entry
  final case class Folder(name: String)          extends Entry

  // `size` is a resolver on Folder and a value on File. The definition of the interface cannot say that.
  val filesSdl = schema.definition("""
    interface Entry { name: String! size: Int! }
    type File implements Entry { name: String! size: Int! }
    type Folder implements Entry { name: String! }
    extend type Folder { size: Int! }
    extend type Query { entries: [Entry!]! }
    """)

  val files: Torpor[IO] = Torpor[IO](
    Source[IO]("files", filesSdl)(
      (
        resolver.root[IO](filesSdl.Query.entries)(_ => IO.pure(List[Entry](File("a", 1), Folder("b")))),
        resolver
          .field[IO](filesSdl.Folder.size)
          .key((folder: Folder) => folder.name)
          .batch((_, keys: NonEmptyList[String]) => IO.pure(keys.toList.map(_ -> 7).toMap))
      )
    )
  )
}

/** Unions and interfaces: a fragment on a member, `__typename` at each level, and a union inside a union. */
final class UnionsSuite extends munit.CatsEffectSuite {
  import UnionsFixture.*

  test("a fragment selects by the class of the value, two levels deep") {
    val query = """{
      expression {
        __typename
        ... on And { values { __typename ... on Leaf { value } } }
        ... on Leaf { value }
      }
      plain { __typename id }
    }"""

    Run(expressions, query).map { response =>
      val data = response.data.hcursor
      assertEquals(data.downField("expression").get[String]("__typename").toOption, Some("And"))
      assertEquals(data.downField("expression").downField("values").downN(1).get[String]("value").toOption, Some("b"))
      assertEquals(
        data.downField("expression").downField("values").downN(0).get[String]("__typename").toOption,
        Some("Leaf")
      )
      assert(data.downField("expression").downField("value").focus.isEmpty, "the Leaf fragment adds nothing to an And")
      assertEquals(data.downField("plain").get[String]("__typename").toOption, Some("Plain"))
      assertEquals(data.downField("plain").get[String]("id").toOption, Some("p1"))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("a field that a source adds to one member is a node that gets that member as its parent") {
    Run(extended, "{ expression { ... on And { count } } }").map { response =>
      assertEquals(response.data.hcursor.downField("expression").get[Int]("count").toOption, Some(2))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("a field selected on an interface comes from the resolver or the value of each implementer") {
    Run(files, "{ entries { __typename name size } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      val entries = response.data.hcursor.downField("entries").values.map(_.toList).getOrElse(Nil)
      assertEquals(entries.flatMap(_.hcursor.get[String]("__typename").toOption), List("File", "Folder"))
      assertEquals(entries.flatMap(_.hcursor.get[Int]("size").toOption), List(1, 7))
    }
  }
}
