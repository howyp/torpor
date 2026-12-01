package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

object BatchArgsFixture {

  val sdl = schema.definition("""
    type Cohort { id: ID! }
    type Workspace { id: ID! }
    extend type Workspace { cohorts(first: Int, after: String): [Cohort!]! }
    extend type Query { workspaces: [Workspace!]! }
    """)

  final case class Workspace(id: String)
  final case class Cohort(id: String)

  type Calls = Ref[IO, List[(Option[Int], List[String])]]

  def torpor(calls: Calls): Torpor[IO] = Torpor[IO](
    Source[IO]("workspaces", sdl)(
      (
        resolver.root[IO](sdl.Query.workspaces)(_ => IO.pure(List(Workspace("w1"), Workspace("w2")))),
        resolver
          .field[IO](sdl.Workspace.cohorts)
          .key((workspace: Workspace) => workspace.id)
          .batch { (args, keys: NonEmptyList[String]) =>
            calls.update(_ :+ (args.first, keys.toList)).as {
              keys.toList.map { id =>
                id -> List(Cohort(s"$id-c1"), Cohort(s"$id-c2"), Cohort(s"$id-c3")).take(args.first.getOrElse(3))
              }.toMap
            }
          }
      )
    )
  )
}

/** The arguments of a field on a parent reach the batch one time for each set of arguments. */
final class BatchArgsSuite extends munit.CatsEffectSuite {
  import BatchArgsFixture.*

  test("two sets of arguments make two calls, each with its arguments and each parent key") {
    for {
      calls    <- Ref.of[IO, List[(Option[Int], List[String])]](Nil)
      response <-
        Run(torpor(calls), "{ workspaces { id two: cohorts(first: 2) { id } one: cohorts(first: 1) { id } } }")
      recorded <- calls.get
    } yield {
      assertEquals(recorded.sortBy(_._1), List(Some(1) -> List("w1", "w2"), Some(2) -> List("w1", "w2")))

      val workspace = response.data.hcursor.downField("workspaces").downArray
      assertEquals(workspace.downField("two").values.map(_.size), Some(2))
      assertEquals(workspace.downField("one").values.map(_.size), Some(1))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("an argument that the query omits is None") {
    for {
      calls    <- Ref.of[IO, List[(Option[Int], List[String])]](Nil)
      response <- Run(torpor(calls), "{ workspaces { cohorts { id } } }")
      recorded <- calls.get
    } yield {
      assertEquals(recorded, List(None -> List("w1", "w2")))
      assertEquals(
        response.data.hcursor.downField("workspaces").downArray.downField("cohorts").values.map(_.size),
        Some(3)
      )
    }
  }
}
