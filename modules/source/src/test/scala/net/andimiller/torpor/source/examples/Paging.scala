package net.andimiller.torpor.source.examples

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.core.Member
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}
import net.andimiller.torpor.relay.{Connection, PageArgs}

import java.util.concurrent.atomic.AtomicInteger

/** Generic result types. `Connection[A]` and `Edge[A]` are the classes of `torpor-relay`, with no change: one class is
  * `PetConnection` in one place and `OwnerConnection` in another. `Box[A]` holds leaves of two different types.
  */
object Paging {

  final case class Pet(id: String, name: String, ownerId: String)
  final case class Owner(id: String, name: String)
  final case class Box[A](label: String, items: List[A])

  val sdl = schema.definition("""
    type PageInfo { hasNextPage: Boolean! hasPreviousPage: Boolean! startCursor: String endCursor: String }
    type Pet { id: ID! name: String! }
    type Owner { id: ID! name: String! }
    type PetEdge { cursor: String! node: Pet! }
    type OwnerEdge { cursor: String! node: Owner! }
    type PetConnection { edges: [PetEdge!]! pageInfo: PageInfo! }
    type OwnerConnection { edges: [OwnerEdge!]! pageInfo: PageInfo! }
    type Scores { label: String! items: [Int!]! }
    type Names { label: String! items: [String!]! }
    extend type Query {
      pets(first: Int, after: String): PetConnection!
      owners(first: Int, after: String): OwnerConnection!
      scores: Scores!
      names: Names!
    }
    extend type Pet { owner: Owner }
    """)

  val allPets   = List(Pet("p1", "Rex", "o1"), Pet("p2", "Tom", "o2"), Pet("p3", "Fido", "o1"))
  val allOwners = List(Owner("o1", "Alice"), Owner("o2", "Bob"))

  val ownerCalls = new AtomicInteger(0)

  val source = Source[IO]("paging", sdl)(
    resolver.root[IO](sdl.Query.pets)(args =>
      IO.pure(Connection.from(allPets, PageArgs(args.first, args.after), _.id))
    ),
    resolver.root[IO](sdl.Query.owners)(args =>
      IO.pure(Connection.from(allOwners, PageArgs(args.first, args.after), _.id))
    ),
    resolver.root[IO](sdl.Query.scores)(_ => IO.pure(Box("scores", List(3, 1, 2)))),
    resolver.root[IO](sdl.Query.names)(_ => IO.pure(Box("names", List("a", "b")))),
    // the parent is a Pet inside an Edge[Pet] inside a Connection[Pet]
    resolver
      .field[IO](sdl.Pet.owner)
      .key((pet: Pet) => pet.ownerId)
      .batch((_, ids: NonEmptyList[String]) =>
        IO { ownerCalls.incrementAndGet(); allOwners.filter(o => ids.exists(_ == o.id)).map(o => o.id -> o).toMap }
      )
  )

  val torpor: Torpor[IO] = Torpor[IO](source)
}
