package net.andimiller.torpor.conformance.differential

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.core.ObjectType
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** A gallery: rooms, exhibits of two kinds, and artists. The schema has each shape that a response can have: an
  * interface, a union, an enum, lists with items that can be null, a list of lists, fields that are null, keys with no
  * result, and resolvers that fail.
  *
  * The data is here. The Torpor resolvers are here too, and they answer in batches. [[Reference]] answers the same
  * fields one parent at a time, with Sangria.
  */
object Gallery {

  val sdl = schema.definition("""
    enum Medium { OIL INK CLAY }

    interface Exhibit {
      id: ID!
      title: String!
      medium: Medium!
      room: Room
    }

    type Painting implements Exhibit {
      id: ID!
      title: String!
      medium: Medium!
      width: Int
      height: Float!
    }

    type Sculpture implements Exhibit {
      id: ID!
      title: String!
      medium: Medium!
      weight: Float
    }

    type Room {
      id: ID!
      name: String!
      floor: Int!
      tags: [String!]!
      notes: [String]
      grid: [[Int!]!]!
    }

    type Artist {
      id: ID!
      name: String!
      born: Int
    }

    union Featured = Painting | Sculpture | Artist

    extend type Painting {
      room: Room
      artist: Artist!
    }

    extend type Sculpture {
      room: Room
      artist: Artist
    }

    extend type Room {
      exhibits(medium: Medium, first: Int = 10): [Exhibit!]!
      curator: Artist!
      audit: String
    }

    extend type Artist {
      works(first: Int): [Exhibit!]
      mentor: Artist
    }

    extend type Query {
      rooms: [Room!]!
      room(id: ID!): Room
      exhibit(id: ID!): Exhibit
      featured: [Featured]!
      artists(ids: [ID!]!): [Artist]!
      count(medium: Medium!): Int!
      fragile: String
    }
    """)

  type Medium = sdl.Medium

  final case class Room(
      id: String,
      name: String,
      floor: Int,
      tags: List[String],
      notes: Option[List[Option[String]]],
      grid: List[List[Int]],
      curatorId: String
  )

  final case class Artist(id: String, name: String, born: Option[Int], mentorId: Option[String])

  final case class Painting(
      id: String,
      title: String,
      medium: Medium,
      width: Option[Int],
      height: Double,
      artistId: String,
      roomId: Option[String]
  )

  final case class Sculpture(
      id: String,
      title: String,
      medium: Medium,
      weight: Option[Double],
      artistId: Option[String],
      roomId: Option[String]
  )

  type Exhibit = Painting | Sculpture

  // `Exhibit` and `Featured` are an interface and a union, so each class that they return says which member it is
  val objectTypes = (ObjectType["Artist", Artist], ObjectType["Painting", Painting], ObjectType["Sculpture", Sculpture])

  // a1 and a2 are the mentor of each other. a3 has no mentor.
  val artists: List[Artist] = List(
    Artist("a1", "Ines", Some(1901), Some("a2")),
    Artist("a2", "Tomas", None, Some("a1")),
    Artist("a3", "Wren", Some(1975), None)
  )

  // The curator of r3 is not an artist that the gallery has: `Room.curator` is non-null, so r3 cannot be read with it.
  val rooms: List[Room] = List(
    Room(
      "r1",
      "Atrium",
      0,
      List("light", "large"),
      Some(List(Some("closed on Monday"), None)),
      List(List(1, 2), Nil),
      "a1"
    ),
    Room("r2", "Vault", -1, Nil, None, Nil, "a3"),
    Room("r3", "Loft", 2, List("new"), Some(Nil), List(List(3)), "nobody")
  )

  // The artist of p3 is not an artist that the gallery has: `Painting.artist` is non-null.
  val paintings: List[Painting] = List(
    Painting("p1", "Harbour", "OIL", Some(120), 80.5, "a1", Some("r1")),
    Painting("p2", "Ledger", "INK", None, 21.0, "a2", Some("r1")),
    Painting("p3", "Untitled", "OIL", Some(40), 40.0, "nobody", None),
    Painting("p4", "Tide", "INK", Some(60), 90.25, "a1", Some("r3"))
  )

  val sculptures: List[Sculpture] = List(
    Sculpture("s1", "Knot", "CLAY", Some(12.5), Some("a3"), Some("r1")),
    Sculpture("s2", "Column", "CLAY", None, None, Some("r2")),
    Sculpture("s3", "Wire", "INK", Some(0.4), Some("a2"), None)
  )

  val exhibits: List[Exhibit] = paintings ++ sculptures

  val featured: List[Option[Painting | Sculpture | Artist]] =
    List(Some(paintings.head), None, Some(artists(2)), Some(sculptures(1)))

  def mediumOf(exhibit: Exhibit): Medium = exhibit match {
    case painting: Painting   => painting.medium
    case sculpture: Sculpture => sculpture.medium
  }

  def roomOf(exhibit: Exhibit): Option[String] = exhibit match {
    case painting: Painting   => painting.roomId
    case sculpture: Sculpture => sculpture.roomId
  }

  def artistOf(exhibit: Exhibit): Option[String] = exhibit match {
    case painting: Painting   => Some(painting.artistId)
    case sculpture: Sculpture => sculpture.artistId
  }

  def exhibit(id: String): Option[Exhibit] = exhibits.find {
    case painting: Painting   => painting.id == id
    case sculpture: Sculpture => sculpture.id == id
  }

  final class Unavailable(what: String) extends RuntimeException(s"$what is not available")

  /** The values of an argument that are worth sending: each id that is there, and one that is not. */
  val roomIds: List[String]    = rooms.map(_.id) :+ "r9"
  val exhibitIds: List[String] = List("p1", "p2", "p3", "p4", "s1", "s2", "s3", "x9")
  val artistIds: List[String]  = artists.map(_.id) :+ "a9"

  private def byId[V](all: List[V])(id: V => String)(keys: NonEmptyList[String]): Map[String, V] =
    all.filter(value => keys.exists(_ == id(value))).map(value => id(value) -> value).toMap

  private val roomsOf                                                                            = (keys: NonEmptyList[String]) => IO.pure(byId(rooms)(_.id)(keys))
  private val artistsOf                                                                          = (keys: NonEmptyList[String]) => IO.pure(byId(artists)(_.id)(keys))

  val torpor: Torpor[IO] = Torpor[IO](
    Source[IO]("gallery", sdl)(
      (
        resolver.root[IO](sdl.Query.rooms)(_ => IO.pure(rooms)),
        resolver.root[IO](sdl.Query.room)(args => IO.pure(rooms.find(_.id == args.id))),
        resolver.root[IO](sdl.Query.exhibit)(args => IO.pure(exhibit(args.id))),
        resolver.root[IO](sdl.Query.featured)(_ => IO.pure(featured)),
        resolver.root[IO](sdl.Query.artists)(args => IO.pure(args.ids.map(id => artists.find(_.id == id)))),
        resolver.root[IO](sdl.Query.count)(args => IO.pure(exhibits.count(mediumOf(_) == args.medium))),
        resolver.root[IO](sdl.Query.fragile)(_ => IO.raiseError[Option[String]](new Unavailable("fragile")))
      ),
      (
        resolver
          .field[IO](sdl.Painting.room)
          .optionalKey((painting: Painting) => painting.roomId)
          .batch((_, keys: NonEmptyList[String]) => roomsOf(keys)),
        resolver
          .field[IO](sdl.Sculpture.room)
          .optionalKey((sculpture: Sculpture) => sculpture.roomId)
          .batch((_, keys: NonEmptyList[String]) => roomsOf(keys)),
        resolver
          .field[IO](sdl.Painting.artist)
          .key((painting: Painting) => painting.artistId)
          .batch((_, keys: NonEmptyList[String]) => artistsOf(keys)),
        resolver
          .field[IO](sdl.Sculpture.artist)
          .optionalKey((sculpture: Sculpture) => sculpture.artistId)
          .batch((_, keys: NonEmptyList[String]) => artistsOf(keys))
      ),
      (
        resolver
          .field[IO](sdl.Room.exhibits)
          .key((room: Room) => room.id)
          .batch { (args, keys: NonEmptyList[String]) =>
            IO.pure(keys.toList.map { id =>
              id -> exhibits
                .filter(exhibit => roomOf(exhibit).contains(id) && args.medium.forall(_ == mediumOf(exhibit)))
                .take(args.first.getOrElse(Int.MaxValue))
            }.toMap)
          },
        resolver
          .field[IO](sdl.Room.curator)
          .key((room: Room) => room.curatorId)
          .batch((_, keys: NonEmptyList[String]) => artistsOf(keys)),
        resolver
          .field[IO](sdl.Room.audit)
          .key((room: Room) => room.id)
          .batch((_, _: NonEmptyList[String]) => IO.raiseError[Map[String, Option[String]]](new Unavailable("audit"))),
        resolver
          .field[IO](sdl.Artist.works)
          .key((artist: Artist) => artist.id)
          .batch { (args, keys: NonEmptyList[String]) =>
            IO.pure(keys.toList.map { id =>
              // an artist with no work has no list, and not an empty list
              val works = exhibits.filter(exhibit => artistOf(exhibit).contains(id))
              id -> Option.when(works.nonEmpty)(works.take(args.first.getOrElse(Int.MaxValue)))
            }.toMap)
          },
        resolver
          .field[IO](sdl.Artist.mentor)
          .optionalKey((artist: Artist) => artist.mentorId)
          .batch((_, keys: NonEmptyList[String]) => artistsOf(keys))
      )
    ),
    objectTypes
  )
}
