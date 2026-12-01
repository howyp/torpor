package net.andimiller.torpor.examples.esi

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import net.andimiller.torpor.examples.esi.client.*

import java.util.concurrent.atomic.AtomicInteger

/** The ESI sources with one more type: a nested type that has no resolver. `examples/esi` has the full suite. */
final class EsiWithDimensionsSuite extends munit.CatsEffectSuite {

  private final class FakeEsi extends EsiApi[IO] {
    val calls                              = new AtomicInteger(0)
    private def counted[A](a: => A): IO[A] = IO { calls.incrementAndGet(); a }

    private val charactersById     = Map(
      1001L -> EsiCharacter(1001L, "Rex", 2001L),
      1002L -> EsiCharacter(1002L, "Mochi", 2002L),
      1003L -> EsiCharacter(1003L, "Biscuit", 2001L)
    )
    private val corporationsById   = Map(
      2001L -> EsiCorporation(2001L, "Hedgerow Holdings", "HEDGE", Some(3001L)),
      2002L -> EsiCorporation(2002L, "Mochi Mining", "MOCHI", None)
    )
    private val alliancesById      = Map(3001L -> EsiAlliance(3001L, "The Prickle", "PRKL"))
    private val systemsById        =
      Map(4001L -> EsiSolarSystem(4001L, "Jita", 5001L), 4002L -> EsiSolarSystem(4002L, "Amarr", 5002L))
    private val constellationsById =
      Map(5001L -> EsiConstellation(5001L, "Kimotoro", 6001L), 5002L -> EsiConstellation(5002L, "Domain", 6002L))
    private val namesById          = Map(6001L -> "The Forge", 6002L -> "Domain")

    private def pick[A](from: Map[Long, A], ids: NonEmptyList[Long]): Map[Long, A]           =
      ids.toList.flatMap(id => from.get(id).map(id -> _)).toMap

    def characterIdByName(name: String): IO[Option[Long]]                                    = counted(Map("Rex" -> 1001L).get(name))
    def characters(ids: NonEmptyList[Long]): IO[Map[Long, EsiCharacter]]                     = counted(pick(charactersById, ids))
    def corporations(ids: NonEmptyList[Long]): IO[Map[Long, EsiCorporation]]                 = counted(pick(corporationsById, ids))
    def alliances(ids: NonEmptyList[Long]): IO[Map[Long, EsiAlliance]]                       = counted(pick(alliancesById, ids))
    def route(origin: Long, destination: Long, flag: Option[String]): IO[Option[List[Long]]] =
      counted(Map((4000L, 5000L) -> List(4001L, 4002L)).get(origin -> destination))
    def systems(ids: NonEmptyList[Long]): IO[Map[Long, EsiSolarSystem]]                      = counted(pick(systemsById, ids))
    def constellations(ids: NonEmptyList[Long]): IO[Map[Long, EsiConstellation]]             = counted(
      pick(constellationsById, ids)
    )
    def names(ids: NonEmptyList[Long]): IO[Map[Long, String]]                                = counted(pick(namesById, ids))
  }

  private def run(query: String): IO[(Json, Int)] = {
    val esi = new FakeEsi
    EsiWithDimensions.torpor(esi).query(query) match {
      case Left(error) => IO.raiseError(new RuntimeException(error.render.mkString("; ")))
      case Right(io)   => io.map(response => (response.toJson, esi.calls.get))
    }
  }

  test("a character by name, with its corporation and alliance, in three calls after the lookup of the name") {
    run("""{ character(name: "Rex") { name corporation { ticker alliance { ticker } } } }""").map {
      case (json, calls) =>
        assertEquals(
          Right(json),
          _root_.io.circe.parser.parse(
            """{"data":{"character":{"name":"Rex","corporation":{"ticker":"HEDGE","alliance":{"ticker":"PRKL"}}}}}"""
          )
        )
        assertEquals(calls, 4)
    }
  }

  test("a nested type with no resolver of its own: read from the value that the parent resolver returned") {
    val esi = new FakeEsi
    EsiWithDimensions
      .torpor(esi)
      .query("{ characters(ids: [1001, 1002]) { name dimensions { height mass } corporation { name } } }") match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            Right(response.toJson),
            _root_.io.circe.parser.parse("""{"data":{"characters":[
              {"name":"Rex","dimensions":{"height":1.55,"mass":61.0},"corporation":{"name":"Hedgerow Holdings"}},
              {"name":"Mochi","dimensions":{"height":1.6,"mass":62.0},"corporation":{"name":"Mochi Mining"}}]}}""")
          )
          assertEquals(
            esi.calls.get,
            2,
            "one call for the characters and one for the corporations: none for dimensions"
          )
        }
    }
  }

  test("the plan has no node for the nested type") {
    val plan =
      EsiWithDimensions
        .torpor(new FakeEsi)
        .plan("{ characters(ids: [1001]) { dimensions { height } corporation { name } } }")
    assertEquals(plan.map(_.nodes.map(_.field.render)), Right(List("Query.characters", "Character.corporation")))
  }
}
