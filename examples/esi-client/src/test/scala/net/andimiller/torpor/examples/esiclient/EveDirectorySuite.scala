package net.andimiller.torpor.examples.esiclient

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.client.GraphQLClient
import net.andimiller.torpor.examples.esi.EsiGraphQL
import net.andimiller.torpor.examples.esi.client.*
import net.andimiller.torpor.http.TorporHttp
import org.http4s.client.Client
import org.http4s.implicits.*

import java.nio.file.{Files, Paths}

/** The client against the ESI example server, in process, with a fake ESI behind the server. */
final class EveDirectorySuite extends munit.CatsEffectSuite {

  private object FakeEsi extends EsiApi[IO] {
    private val characters     = Map(
      1001L -> EsiCharacter(id = 1001L, name = "Rex", corporationId = 2001L),
      1002L -> EsiCharacter(id = 1002L, name = "Mochi", corporationId = 2002L)
    )
    private val corporations   = Map(
      2001L -> EsiCorporation(id = 2001L, name = "Hedgerow Holdings", ticker = "HEDGE", allianceId = Some(3001L)),
      2002L -> EsiCorporation(id = 2002L, name = "Mochi Mining", ticker = "MOCHI", allianceId = None)
    )
    private val alliances      = Map(3001L -> EsiAlliance(id = 3001L, name = "The Prickle", ticker = "PRKL"))
    private val systems        = Map(
      4001L -> EsiSolarSystem(id = 4001L, name = "Jita", constellationId = 5001L),
      4002L -> EsiSolarSystem(id = 4002L, name = "Amarr", constellationId = 5002L)
    )
    private val constellations = Map(
      5001L -> EsiConstellation(id = 5001L, name = "Kimotoro", regionId = 6001L),
      5002L -> EsiConstellation(id = 5002L, name = "Throne Worlds", regionId = 6002L)
    )
    private val regions        = Map(6001L -> "The Forge", 6002L -> "Domain")

    private def some[A](ids: NonEmptyList[Long], all: Map[Long, A]): IO[Map[Long, A]]        =
      IO.pure(ids.toList.flatMap(id => all.get(id).map(id -> _)).toMap)

    def characterIdByName(name: String): IO[Option[Long]]                                    =
      IO.pure(characters.collectFirst { case (id, character) if character.name == name => id })

    def characters(ids: NonEmptyList[Long]): IO[Map[Long, EsiCharacter]]                     = some(ids, characters)
    def corporations(ids: NonEmptyList[Long]): IO[Map[Long, EsiCorporation]]                 = some(ids, corporations)
    def alliances(ids: NonEmptyList[Long]): IO[Map[Long, EsiAlliance]]                       = some(ids, alliances)
    def systems(ids: NonEmptyList[Long]): IO[Map[Long, EsiSolarSystem]]                      = some(ids, systems)
    def constellations(ids: NonEmptyList[Long]): IO[Map[Long, EsiConstellation]]             = some(ids, constellations)
    def names(ids: NonEmptyList[Long]): IO[Map[Long, String]]                                = some(ids, regions)
    def route(origin: Long, destination: Long, flag: Option[String]): IO[Option[List[Long]]] =
      IO.pure(Option.when(origin == 4001L && destination == 4002L)(List(4001L, 4002L)))
  }

  private val graphql: GraphQLClient[IO] =
    new GraphQLClient[IO](
      Client.fromHttpApp(TorporHttp.routes(EsiGraphQL.server(FakeEsi)).orNotFound),
      uri"/graphql"
    )

  private val directory = new EveDirectory[IO](graphql)

  test("a character, with its corporation and its alliance") {
    directory.affiliationOf("Rex").map(assertEquals(_, Some("Rex [HEDGE] <The Prickle>")))
  }

  test("a character whose corporation has no alliance") {
    directory.affiliationOf("Mochi").map(assertEquals(_, Some("Mochi [MOCHI]")))
  }

  test("a character that ESI does not know") {
    directory.affiliationOf("Nobody").map(assertEquals(_, None))
  }

  test("an ID is read as a Long, by the binding that the client gives it") {
    graphql.run(EsiOperations.affiliation(name = "Rex")).map { data =>
      val id: Option[Long] = data.character.map(_.id)
      assertEquals(id, Some(1001L))
    }
  }

  test("the members of a union are read by their views") {
    directory
      .groupsOf(List(1001L, 1002L))
      .map(assertEquals(_, Map("Rex" -> List("[HEDGE]", "The Prickle"), "Mochi" -> List("[MOCHI]"))))
  }

  test("a route, with the region of each system") {
    directory.routeBetween(4001L, 4002L).map(assertEquals(_, Some(List("Jita (The Forge)", "Amarr (Domain)"))))
  }

  test("an operation that does not fit the schema does not compile") {
    val errors = compileErrors("""EsiOperations.esi.operation("{ character(name: \"Rex\") { nickname } }")""")
    assert(errors.contains("Cannot query field 'nickname' on type 'Character'"), errors)
  }

  test("an ID variable takes the Scala type of its binding") {
    val errors = compileErrors("""EsiOperations.groups(ids = List("1001"))""")
    assert(errors.contains("the variables do not fit the operation"), errors)
  }

  test("the schema of the client is the schema that the server serves") {
    def lines(text: String) = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
    val served              = Files.readString(Paths.get("examples/esi/src/test/resources/full.graphqls"))
    assertEquals(lines(EsiSchema.sdl), lines(served))
  }
}
