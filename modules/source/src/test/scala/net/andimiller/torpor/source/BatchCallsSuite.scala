package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO}
import io.circe.{ACursor, Json}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

import scala.concurrent.duration.*

/** Two resolvers that can end only if both are running at the same time: each one tells the other that it started, and
  * then waits for the other. A resolver that waits too long fails, which is an error in the response.
  */
object MeetingFixture {

  final class Meeting(first: Deferred[IO, Unit], second: Deferred[IO, Unit]) {
    private def meet(mine: Deferred[IO, Unit], other: Deferred[IO, Unit]): IO[Unit] =
      mine.complete(()) *> other.get.timeout(5.seconds)

    val one: IO[Unit] = meet(first, second)
    val two: IO[Unit] = meet(second, first)
  }

  object Meeting {
    def make: IO[Meeting] =
      for {
        first  <- Deferred[IO, Unit]
        second <- Deferred[IO, Unit]
      } yield new Meeting(first, second)
  }

  final case class Crate(id: String)
  final case class Pallet(id: String)

  val sdl = schema.definition("""
    type Crate { id: ID! }
    type Pallet { id: ID! }
    extend type Crate { weight: String! pallet: Pallet! }
    extend type Pallet { bay: String! }
    extend type Query { left: String! right: String! crate: Crate! }
    """)

  private def all[V](value: V)(keys: NonEmptyList[String]): Map[String, V] = keys.toList.map(_ -> value).toMap

  /** `Crate.weight` needs only the crate. `Pallet.bay` needs the pallet, which needs the crate. */
  def torpor(roots: Meeting, depths: Meeting): Torpor[IO] = Torpor[IO](
    Source[IO]("crates", sdl)(
      (
        resolver.root[IO](sdl.Query.left)(_ => roots.one.as("left")),
        resolver.root[IO](sdl.Query.right)(_ => roots.two.as("right")),
        resolver.root[IO](sdl.Query.crate)(_ => IO.pure(Crate("c1")))
      ),
      (
        resolver
          .field[IO](sdl.Crate.weight)
          .key((crate: Crate) => crate.id)
          .batch((_, keys: NonEmptyList[String]) => depths.one.as(all("heavy")(keys))),
        resolver
          .field[IO](sdl.Crate.pallet)
          .key((crate: Crate) => crate.id)
          .batch((_, keys: NonEmptyList[String]) => IO.pure(all(Pallet("p1"))(keys))),
        resolver
          .field[IO](sdl.Pallet.bay)
          .key((pallet: Pallet) => pallet.id)
          .batch((_, keys: NonEmptyList[String]) => depths.two.as(all("bay 4")(keys)))
      )
    )
  )
}

/** How Torpor calls resolvers: one call for each node at each depth, only for the fields that the query selects, only
  * for the parents that are there, and at the same time where one node does not need another.
  */
final class BatchCallsSuite extends munit.CatsEffectSuite {
  import Fleet.*

  private def items(cursor: ACursor): List[ACursor] = cursor.values.toList.flatten.map(_.hcursor)

  test("keyed fields three levels deep are one call for each level, and each position has the value of its key") {
    run("{ depots { trucks { id driver { name agency { name } } } } }").flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)

      val positions =
        items(response.data.hcursor.downField("depots")).flatMap(depot => items(depot.downField("trucks")))
      assertEquals(positions.size, 28)
      positions.foreach { truck =>
        val id = truck.get[String]("id").toOption
        assertEquals(
          truck.downField("driver").get[String]("name").toOption,
          id.flatMap(driverOf).map(_.name),
          s"the driver of $id"
        )
      }

      for {
        trucks   <- calls.of("trucks")
        drivers  <- calls.of("driver")
        agencies <- calls.of("agency")
      } yield {
        assertEquals(trucks, List(List("d1", "d2", "d3")))
        assertEquals(drivers.map(_.sorted), List(List("dr1", "dr2", "dr3", "dr4")), "28 positions, 4 keys, 1 call")
        assertEquals(agencies.map(_.sorted), List(List("ag1", "ag2")))
      }
    }
  }

  test("a parent with no key is not sent to the batch, and its field is null with no error") {
    // t3 is the truck of dr4, the driver that has no agency
    run("""{ truck(id: "t3") { driver { id agency { name } } } }""").flatMap { case (response, calls) =>
      val driver = response.data.hcursor.downField("truck").downField("driver")
      assertEquals(driver.get[String]("id").toOption, Some("dr4"))
      assertEquals(driver.downField("agency").focus, Some(Json.Null))
      assertEquals(response.errors.toList, Nil)
      calls.of("agency").map(assertEquals(_, Nil))
    }
  }

  test("a field that the query does not select is not resolved") {
    run("{ depots { name } }").flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      calls.of("trucks").map(assertEquals(_, Nil))
    }
  }

  test("a field under @skip is not resolved") {
    run("{ depots { name trucks @skip(if: true) { id } } }").flatMap { case (response, calls) =>
      assertEquals(response.errors.toList, Nil)
      calls.of("trucks").map(assertEquals(_, Nil))
    }
  }

  test("a keyed field under a parent that is null is not called") {
    run("""{ truck(id: "nothing") { driver { name } } }""").flatMap { case (response, calls) =>
      assertEquals(response.data.hcursor.downField("truck").focus, Some(Json.Null))
      assertEquals(response.errors.toList, Nil)
      calls.of("driver").map(assertEquals(_, Nil))
    }
  }

  // One node is one field at one path: the planner does not share a node between two paths, so `Truck.driver` is
  // called one time for each path.
  test("the same field at two paths is one call".fail) {
    run("""{ depots { trucks { driver { name } } } truck(id: "t1") { driver { name } } }""").flatMap {
      case (response, calls) =>
        assertEquals(response.errors.toList, Nil)
        calls.of("driver").map(made => assertEquals(made.size, 1, made))
    }
  }

  test("two aliases of a root field with different arguments have their own answers") {
    run("{ one: trucks(first: 1) { id } three: trucks(first: 3) { id } }").map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(items(response.data.hcursor.downField("one")).map(_.get[String]("id").toOption), List(Some("t1")))
      assertEquals(items(response.data.hcursor.downField("three")).size, 3)
    }
  }

  test("two aliases of a keyed field with different selections have their own selections") {
    run("{ trucks(first: 2) { byId: driver { id } byName: driver { name } } }").map { case (response, _) =>
      assertEquals(response.errors.toList, Nil)
      val first = response.data.hcursor.downField("trucks").downArray
      assertEquals(first.downField("byId").focus, Some(Json.obj("id" -> Json.fromString("dr2"))))
      assertEquals(first.downField("byName").focus, Some(Json.obj("name" -> Json.fromString("Driver 2"))))
    }
  }

  // ---- nodes that do not need each other run at the same time ----

  import MeetingFixture.Meeting

  private def meeting(query: String): IO[Json] =
    for {
      roots    <- Meeting.make
      depths   <- Meeting.make
      response <- Run(MeetingFixture.torpor(roots, depths), query)
    } yield {
      assertEquals(response.errors.toList, Nil, "a resolver waited for the other one, which did not start")
      response.data
    }

  test("two root fields run at the same time") {
    meeting("{ left right }").map { data =>
      assertEquals(data, Json.obj("left" -> Json.fromString("left"), "right" -> Json.fromString("right")))
    }
  }

  test("a node does not wait for a node at its depth that it does not need") {
    // `weight` ends only after `bay` starts, and `bay` is one level deeper than `weight`
    meeting("{ crate { weight pallet { bay } } }").map { data =>
      val crate = data.hcursor.downField("crate")
      assertEquals(crate.get[String]("weight").toOption, Some("heavy"))
      assertEquals(crate.downField("pallet").get[String]("bay").toOption, Some("bay 4"))
    }
  }
}
