package net.andimiller.torpor.examples.esi

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.core.{Binding, Bindings}
import net.andimiller.torpor.examples.esi.client.*
import net.andimiller.torpor.core.Member
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}
import net.andimiller.torpor.core.Arguments
import net.andimiller.torpor.core.FieldCoordinate.Of
import net.andimiller.torpor.core.Sdl.TypeFields
import net.andimiller.torpor.source.Produces

/** The sources of `EsiGraphQL` with one more type: `CharacterDimensions`, an object type that has no resolver. The
  * value that the `character` resolver returns holds it.
  */
object EsiWithDimensions {

  // ESI ids are numbers, so each fragment reads its `ID` arguments as a Long
  private val ids = Bindings(Binding.scalar["ID", Long], Binding.result["ID", Long])

  val characters =
    schema
      .binds(ids)
      .definition("""
      |type CharacterDimensions { height: Float! mass: Float! }
      |type Character { id: ID! name: String! dimensions: CharacterDimensions!}
      |extend type Query {
      |  character(id: ID, name: String): Character
      |  characters(ids: [ID!]!): [Character!]!
      |}
      |""".stripMargin)

  // The Scala types for the two SDL types above. `dimensions` is a field of the `Character` definition, so it has no
  // resolver and no source: the value that the `character` resolver returns already holds it, and the response writer
  // reads it from there. `corporationId` is not in the SDL: it is the key for the `universe` source.
  final case class CharacterDimensions(height: Double, mass: Double)
  final case class Character(id: Long, name: String, corporationId: Long, dimensions: CharacterDimensions)

  /** ESI has no dimensions, so this example derives them from the id. */
  def character(esi: EsiCharacter): Character =
    Character(
      esi.id,
      esi.name,
      esi.corporationId,
      CharacterDimensions(height = 1.5 + (esi.id % 10) / 20.0, mass = 60.0 + esi.id % 40)
    )

  // bound to a val, so that its arguments have a name: `characterField.Args`
  val characterField
      : Of["Query", "character", Arguments { val id: Option[Long]; val name: Option[String] }, "Character"] {
        type Args = Arguments { val id: Option[Long]; val name: Option[String] }
      } = characters.Query.character

  def charactersSource(api: EsiApi[IO]) =
    Source[IO]("characters", characters)(
      resolver.root[IO](characterField) { (args: characterField.Args) =>
        (args.id, args.name) match {
          case (Some(id), None)   => api.characters(NonEmptyList.one(id)).map(_.get(id).map(character))
          case (None, Some(name)) =>
            api.characterIdByName(name).flatMap {
              case None     => IO.pure(Option.empty[Character])
              case Some(id) => api.characters(NonEmptyList.one(id)).map(_.get(id).map(character))
            }
          case _                  => IO.raiseError(new IllegalArgumentException("give exactly one of 'id' or 'name'"))
        }
      },
      resolver.root[IO](characters.Query.characters) { args =>
        NonEmptyList.fromList(args.ids) match {
          case None      => IO.pure(List.empty[Character])
          case Some(ids) => api.characters(ids).map(byId => args.ids.flatMap(byId.get).map(character))
        }
      }
    )

  val universe =
    schema
      .binds(ids)
      .definition("""type Corporation { id: ID! name: String! ticker: String! }
      |type Alliance { id: ID! name: String! ticker: String! }
      |type Region { id: ID! name: String! }
      |extend type Character { corporation: Corporation! }
      |extend type Corporation { alliance: Alliance }
      |extend type SolarSystem { constellation: Constellation! }
      |extend type Constellation { region: Region! }
      |""".stripMargin)

  def universeSource(api: EsiApi[IO]) =
    Source[IO]("universe", universe)(
      resolver
        .field[IO](universe.Character.corporation)
        .key((character: Character) => character.corporationId)
        .batch((_, ids: NonEmptyList[Long]) => api.corporations(ids)),
      resolver
        .field[IO](universe.Corporation.alliance)
        .optionalKey((corporation: EsiCorporation) => corporation.allianceId)
        .batch((_, ids: NonEmptyList[Long]) => api.alliances(ids)),
      resolver
        .field[IO](universe.SolarSystem.constellation)
        .key((system: EsiSolarSystem) => system.constellationId)
        .batch((_, ids: NonEmptyList[Long]) => api.constellations(ids)),
      resolver
        .field[IO](universe.Constellation.region)
        .key((constellation: EsiConstellation) => constellation.regionId)
        .batch((_, ids: NonEmptyList[Long]) =>
          api.names(ids).map(_.map { case (id, name) => id -> EsiRegion(id, name) })
        )
    )

  val routes =
    schema
      .binds(ids)
      .definition("""type SolarSystem { id: ID! name: String! }
      |type Constellation { id: ID! name: String! }
      |extend type Query { route(origin: ID!, destination: ID!, flag: String): [SolarSystem!] }
      |""".stripMargin)

  def routesSource(api: EsiApi[IO]) =
    Source[IO]("routes", routes)(
      resolver.root[IO](routes.Query.route) { args =>
        api.route(args.origin, args.destination, args.flag).flatMap {
          case None      => IO.pure(Option.empty[List[EsiSolarSystem]])
          case Some(ids) =>
            NonEmptyList.fromList(ids.distinct) match {
              case None      => IO.pure(Option(List.empty[EsiSolarSystem]))
              case Some(nel) => api.systems(nel).map(byId => Option(ids.flatMap(byId.get)))
            }
        }
      }
    )

  /** No `startup`: this either compiles, or the sources are wrong. */
  def torpor(api: EsiApi[IO]): Torpor[IO] =
    Torpor[IO]((universeSource(api), charactersSource(api), routesSource(api)))
}
