package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import net.andimiller.torpor.core.{Response, Value}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** Depots that share trucks, trucks that share drivers, and drivers that share agencies. Each resolver records the keys
  * of each call, so a test can read the calls and not only the data.
  */
object Fleet {

  final case class Depot(id: String, name: String, truckIds: List[String])
  final case class Truck(id: String, plate: String, driverId: String)
  final case class Driver(id: String, name: String, agencyId: Option[String])
  final case class Agency(id: String, name: String)

  val agencies: List[Agency] = List(Agency("ag1", "Northern"), Agency("ag2", "Coastal"))

  // Four drivers over two agencies. The last driver has no agency.
  val drivers: List[Driver] =
    (1 to 4).toList.map(i => Driver(s"dr$i", s"Driver $i", Option.when(i < 4)(s"ag${i % 2 + 1}")))

  // Twelve trucks over four drivers
  val trucks: List[Truck]   = (1 to 12).toList.map(i => Truck(s"t$i", s"PLATE-$i", s"dr${i % 4 + 1}"))

  // Three depots that hold some of the same trucks: 28 positions for 12 trucks
  val depots: List[Depot] = List(
    Depot("d1", "East", trucks.slice(0, 8).map(_.id)),
    Depot("d2", "West", trucks.slice(4, 12).map(_.id)),
    Depot("d3", "Quay", trucks.map(_.id))
  )

  def driverOf(truck: String): Option[Driver] =
    trucks.find(_.id == truck).flatMap(found => drivers.find(_.id == found.driverId))

  val sdl = schema.definition("""
    interface Asset { id: ID! }
    type Depot implements Asset { id: ID! name: String! }
    type Truck implements Asset { id: ID! plate: String! }
    type Driver { id: ID! name: String! }
    type Agency { id: ID! name: String! }
    extend type Depot { trucks: [Truck!]! }
    extend type Truck { driver: Driver! }
    extend type Driver { agency: Agency }
    extend type Query {
      depots: [Depot!]!
      truck(id: ID!): Truck
      trucks(first: Int!): [Truck!]!
    }
    """)

  /** The keys of each call to each resolver, in the order of the calls. */
  final class Calls(log: Ref[IO, Vector[(String, List[String])]]) {
    def record(resolver: String, keys: List[String]): IO[Unit] = log.update(_ :+ (resolver -> keys))

    def of(resolver: String): IO[List[List[String]]] =
      log.get.map(_.toList.collect { case (`resolver`, keys) => keys })
  }

  def torpor(calls: Calls): Torpor[IO] = Torpor[IO](
    Source[IO]("fleet", sdl)(
      (
        resolver.root[IO](sdl.Query.depots)(_ => calls.record("depots", Nil).as(depots)),
        resolver.root[IO](sdl.Query.truck)(args =>
          calls.record("truck", List(args.id)).as(trucks.find(_.id == args.id))
        ),
        resolver.root[IO](sdl.Query.trucks)(args => IO.pure(trucks.take(args.first)))
      ),
      (
        resolver
          .field[IO](sdl.Depot.trucks)
          .key((depot: Depot) => depot.id)
          .batch { (_, ids: NonEmptyList[String]) =>
            calls.record("trucks", ids.toList).as {
              depots
                .filter(depot => ids.exists(_ == depot.id))
                .map { depot =>
                  depot.id -> trucks.filter(truck => depot.truckIds.contains(truck.id))
                }
                .toMap
            }
          },
        resolver
          .field[IO](sdl.Truck.driver)
          .key((truck: Truck) => truck.driverId)
          .batch { (_, ids: NonEmptyList[String]) =>
            calls
              .record("driver", ids.toList)
              .as(drivers.filter(driver => ids.exists(_ == driver.id)).map(driver => driver.id -> driver).toMap)
          },
        resolver
          .field[IO](sdl.Driver.agency)
          .optionalKey((driver: Driver) => driver.agencyId)
          .batch { (_, ids: NonEmptyList[String]) =>
            calls
              .record("agency", ids.toList)
              .as(agencies.filter(agency => ids.exists(_ == agency.id)).map(agency => agency.id -> agency).toMap)
          }
      )
    )
  )

  /** A new server for each run, so the calls of one test are not the calls of another. A request that is refused fails
    * the test.
    */
  def run(query: String, variables: Map[String, Value] = Map.empty): IO[(Response, Calls)] =
    Ref.of[IO, Vector[(String, List[String])]](Vector.empty).map(new Calls(_)).flatMap { calls =>
      torpor(calls).query(query, None, variables) match {
        case Left(error)     => IO.raiseError(new AssertionError(error.render.mkString("\n")))
        case Right(response) => response.map(_ -> calls)
      }
    }
}
