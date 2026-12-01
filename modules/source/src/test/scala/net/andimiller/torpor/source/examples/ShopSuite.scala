package net.andimiller.torpor.source.examples

import cats.effect.IO
import io.circe.Json
import io.circe.parser.parse
import net.andimiller.torpor.snapshot.{SnapshotStore, StoredRun}
import net.andimiller.torpor.source.RunOutcome

final class ShopSuite extends munit.CatsEffectSuite {

  private def json(text: String): Json = parse(text).fold(e => fail(e.message), identity)

  test("nested objects, enum, custom scalar, nullable, a scalar extension, and a key from a nested value") {
    val calls = new Shop.Calls
    Shop
      .torpor(calls)
      .query(
        "{ count pets { id name species nickname born ageInDays toys { name maker { name } } owner { name address { city } } } }"
      ) match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            response.data,
            json("""{
              "count": 2,
              "pets": [
                {"id":"p1","name":"Rex","species":"DOG","nickname":"Rexy","born":"2020-01-02","ageInDays":2191,
                 "toys":[{"name":"ball","maker":{"name":"Acme"}},{"name":"rope","maker":null}],
                 "owner":{"name":"Alice","address":{"city":"Leeds"}}},
                {"id":"p2","name":"Tom","species":"CAT","nickname":null,"born":"2021-03-04","ageInDays":1764,
                 "toys":[{"name":"mouse","maker":{"name":"Acme"}}],
                 "owner":null}
              ]}""")
          )
          assertEquals(calls.makers.get, 1, "three toys on two pets, two distinct makers, one call")
          assertEquals(calls.owners.get, 1)
          assertEquals(response.errors.toList.map(e => e.code -> e.path.size), List("MISSING_KEY" -> 5))
        }
    }
  }

  test("a union and an interface: __typename and fragments come from the Scala class") {
    Shop
      .torpor(new Shop.Calls)
      .query(
        "{ search { __typename ... on Pet { name species } ... on Owner { name address { city } } } node { __typename id } }"
      ) match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            response.toJson,
            json("""{"data":{
              "search":[{"__typename":"Pet","name":"Rex","species":"DOG"},{"__typename":"Owner","name":"Alice","address":{"city":"Leeds"}}],
              "node":{"__typename":"Owner","id":"o1"}}}""")
          )
        }
    }
  }

  test("a run suspends, goes through a JSON string, and resumes in a new instance with Scala values") {
    val query = "{ adoption { id status pet { name toys { maker { name } } } } count }"
    for {
      before  <- SnapshotStore.inMemory[IO]
      first   <- Shop.durable(new Shop.Calls).durable(before).start(query)
      runId    = first match {
                   case Right(RunOutcome.Suspended(runId, waiting)) =>
                     assertEquals(waiting.values.toList, List(Json.fromString("job-42")))
                     runId -> waiting.keys.head
                   case other                                       => fail(s"expected a suspended run, got $other")
                 }
      // only a JSON string goes from the first server to the second
      text    <- before.load(runId._1).map(stored => StoredRun.toJson(stored.get).noSpaces)
      after   <- SnapshotStore.inMemory[IO]
      _       <- after.create(runId._1, StoredRun.fromJson(json(text)).fold(e => fail(e), identity))
      calls    = new Shop.Calls
      resumed <- Shop
                   .durable(calls)
                   .durable(after)
                   .resume(runId._1, Map(runId._2 -> Json.obj("status" -> Json.fromString("approved"))))
    } yield resumed match {
      case Right(RunOutcome.Finished(response)) =>
        assertEquals(
          response.toJson,
          json(
            """{"data":{"adoption":{"id":"a1","status":"approved job-42","pet":{"name":"Tom","toys":[{"maker":{"name":"Acme"}}]}},"count":2}}"""
          )
        )
        assertEquals(
          calls.petsById.get,
          1,
          "the child read petId, which is not in the SDL, from the restored Scala value"
        )
      case other                                => fail(s"expected a finished run, got $other")
    }
  }
}
