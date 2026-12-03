package net.andimiller.torpor.examples.esiclient

import cats.Functor
import cats.syntax.functor.*
import net.andimiller.torpor.client.{Api, GraphQLClient}
import net.andimiller.torpor.core.{Binding, Bindings}

/** The operations of the ESI client. Each one compiles only if it is valid against [[EsiSchema]], and the compiler
  * makes the type of its response from the fields that it selects.
  */
object EsiOperations {

  // ESI ids are numbers, so this client reads and writes each `ID` as a Long, as the server does. A client in the same
  // build as its server can take the server's `Bindings` value. This client knows only the schema, so it has its own
  val ids = Bindings(
    Binding.scalar["ID", Long] // 'ID' is a Long, in variables and in the response
  )

  val esi = Api.binds(ids).definition(EsiSchema.sdl)

  /** A character by name, with its corporation and its alliance, if it has one. */
  val affiliation = esi.operation(
    """
      query Affiliation($name: String!) {
        character(name: $name) {   # Null when ESI knows no such character
          id                       # A Long, by the binding of 'ID'
          name
          corporation {
            ticker
            alliance { name }      # Null when the corporation has no alliance
          }
        }
      }
    """
  )

  /** The groups of some characters: for each one, its corporation, then its alliance. `Group` is a union. */
  val groups = esi.operation(
    """
      query Groups($ids: [ID!]!) {
        characters(ids: $ids) {
          name
          groups {
            ... on Corporation { name ticker } # Every member selects 'name'
            ... on Alliance { name }           # Only a corporation has 'ticker' here
          }
        }
      }
    """
  )

  /** The systems on a route, each with its region. `flag` has no default, and the server's default applies when it is
    * not sent.
    */
  val route = esi.operation(
    """
      query Route($origin: ID!, $destination: ID!, $flag: String) {
        route(origin: $origin, destination: $destination, flag: $flag) {
          name
          constellation { region { name } }
        }
      }
    """
  )
}

/** What a service asks of the ESI GraphQL server, as Scala values. */
final class EveDirectory[F[_]: Functor](graphql: GraphQLClient[F]) {

  import EsiOperations.*

  /** "Rex [HEDGE] <The Prickle>": a character's name, the ticker of its corporation, and the name of its alliance. */
  def affiliationOf(name: String): F[Option[String]] =
    graphql
      .run(affiliation(name = name))
      .map(_.character.map { character =>
        val alliance = character.corporation.alliance.fold("")(alliance => s" <${alliance.name}>")
        s"${character.name} [${character.corporation.ticker}]$alliance"
      })

  /** For each character, the names of its groups: a corporation by its ticker, and an alliance by its name. */
  def groupsOf(characters: List[Long]): F[Map[String, List[String]]] =
    graphql
      .run(groups(ids = characters))
      .map(_.characters.map { character =>
        character.name -> character.groups.map { group =>
          group.asCorporation.fold(group.name)(corporation => s"[${corporation.ticker}]") // A view for each member
        }
      }.toMap)

  /** The systems from `origin` to `destination`, each as "System (Region)". `None` when ESI knows no route. */
  def routeBetween(origin: Long, destination: Long): F[Option[List[String]]] =
    graphql
      .run(
        route(
          origin = origin,
          destination = destination,
          flag = None // Not sent: the server takes its default
        )
      )
      .map(_.route.map(_.map(system => s"${system.name} (${system.constellation.region.name})")))
}
