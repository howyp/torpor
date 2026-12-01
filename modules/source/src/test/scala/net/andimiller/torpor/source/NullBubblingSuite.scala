package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.Json
import net.andimiller.torpor.core.{FieldError, PathSegment}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

object NullBubblingFixture {

  final case class Parent(id: String)
  final case class Child(id: String)

  val parents = List(Parent("p1"), Parent("p2"), Parent("p3"))

  /** `p2` has no child. */
  def children(keys: NonEmptyList[String]): IO[Map[String, Child]] =
    IO.pure(keys.toList.filterNot(_ == "p2").map(id => id -> Child(s"$id-child")).toMap)

  val nullableChildSdl                                             = schema.definition("""
    type Child { id: ID! }
    type Parent { id: ID! }
    extend type Parent { child: Child }
    extend type Query { parents: [Parent]! }
    """)

  val nullableChild: Torpor[IO] = Torpor[IO](
    Source[IO]("bubbling", nullableChildSdl)(
      (
        resolver.root[IO](nullableChildSdl.Query.parents)(_ => IO.pure(parents)),
        resolver
          .field[IO](nullableChildSdl.Parent.child)
          .key((parent: Parent) => parent.id)
          .batch((_, keys: NonEmptyList[String]) => children(keys))
      )
    )
  )

  val nullableParentSdl = schema.definition("""
    type Child { id: ID! }
    type Parent { id: ID! }
    extend type Parent { child: Child! }
    extend type Query { parents: [Parent]! }
    """)

  val nullableParent: Torpor[IO] = Torpor[IO](
    Source[IO]("bubbling", nullableParentSdl)(
      (
        resolver.root[IO](nullableParentSdl.Query.parents)(_ => IO.pure(parents)),
        resolver
          .field[IO](nullableParentSdl.Parent.child)
          .key((parent: Parent) => parent.id)
          .batch((_, keys: NonEmptyList[String]) => children(keys))
      )
    )
  )

  val nonNullSdl = schema.definition("""
    type Child { id: ID! }
    type Parent { id: ID! }
    extend type Parent { child: Child! }
    extend type Query { parents: [Parent!]! }
    """)

  val nonNull: Torpor[IO] = Torpor[IO](
    Source[IO]("bubbling", nonNullSdl)(
      (
        resolver.root[IO](nonNullSdl.Query.parents)(_ => IO.pure(parents)),
        resolver
          .field[IO](nonNullSdl.Parent.child)
          .key((parent: Parent) => parent.id)
          .batch((_, keys: NonEmptyList[String]) => children(keys))
      )
    )
  )
}

/** A null in a non-null position makes the nearest nullable ancestor null. The error keeps the path of the cause. */
final class NullBubblingSuite extends munit.CatsEffectSuite {
  import NullBubblingFixture.*

  private val childOfSecond = List(PathSegment.Field("parents"), PathSegment.Index(1), PathSegment.Field("child"))

  test("a non-null child that is null makes its nullable parent null, and the error keeps its path") {
    Run(nullableParent, "{ parents { id child { id } } }").map { response =>
      val parents = response.data.hcursor.downField("parents")
      assertEquals(parents.downN(0).downField("child").get[String]("id").toOption, Some("p1-child"))
      assert(parents.downN(1).focus.contains(Json.Null), "the parent with no child is null")
      assertEquals(parents.downN(2).downField("child").get[String]("id").toOption, Some("p3-child"))

      val errors = response.errors.toList
      assertEquals(errors.map(_.code), List(FieldError.MissingKey), "there is no second error for the null")
      assertEquals(errors.head.path, childOfSecond)
    }
  }

  test("a nullable child that is null stays null, with no added error") {
    Run(nullableChild, "{ parents { id child { id } } }").map { response =>
      val second = response.data.hcursor.downField("parents").downN(1)
      assertEquals(second.get[String]("id").toOption, Some("p2"))
      assert(second.downField("child").focus.contains(Json.Null))
      assertEquals(response.errors.toList.map(_.code), List(FieldError.MissingKey))
    }
  }

  test("a null that no ancestor can hold makes data null") {
    Run(nonNull, "{ parents { child { id } } }").map { response =>
      assert(response.data.isNull)
      assertEquals(response.errors.toList.map(_.code), List(FieldError.MissingKey))
      assertEquals(response.errors.toList.head.path, childOfSecond)
    }
  }

  test("a non-null field of a value is not selected, so its parent is not null") {
    Run(nonNull, "{ parents { id } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(response.data.hcursor.downField("parents").values.map(_.size), Some(3))
    }
  }
}
