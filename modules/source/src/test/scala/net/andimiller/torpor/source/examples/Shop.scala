package net.andimiller.torpor.source.examples

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.{Codec, Decoder, Encoder, Json}
import net.andimiller.torpor.core.Step
import net.andimiller.torpor.core.{Binding, ObjectType}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{DurableTorpor, Source, Torpor, resolver}

import java.time.LocalDate
import java.util.concurrent.atomic.AtomicInteger

/** Shapes that the ESI example does not have: a union, an interface, nested objects, an enum, a custom scalar, a
  * nullable field, a scalar that a source adds, and a key that a resolver reads from a nested value.
  */
object Shop {

  enum Species { case DOG, CAT }
  given Codec[Species] = Codec.from(Decoder[String].map(Species.valueOf), Encoder[String].contramap(_.toString))

  sealed trait Anything derives Codec.AsObject
  final case class Toy(name: String, makerId: String) derives Codec.AsObject
  final case class Pet(
      id: String,
      name: String,
      species: Species,
      toys: List[Toy],
      nickname: Option[String],
      born: LocalDate,
      ownerId: Option[String]
  )                                                                  extends Anything
      derives Codec.AsObject
  final case class Address(city: String) derives Codec.AsObject
  final case class Owner(id: String, name: String, address: Address) extends Anything derives Codec.AsObject
  final case class Maker(name: String) derives Codec.AsObject
  final case class Adoption(id: String, status: String, petId: String) derives Codec.AsObject

  // `Pet` and `Owner` are the cases of `Anything`, and each has the name of its SDL type
  val objects = ObjectType.sealedTrait["Anything", Anything]

  val pets = schema
    .binds(Binding.scalar["Date", LocalDate], Binding.enumeration["Species", Species])
    .definition("""
    scalar Date
    enum Species { DOG CAT }
    interface Node { id: ID! }
    type Toy { name: String! }
    type Pet implements Node { id: ID! name: String! species: Species! toys: [Toy!]! nickname: String born: Date! }
    union Anything = Pet | Owner
    extend type Query { pets: [Pet!]! search: [Anything!]! node: Node count: Int! }
    """)

  val owners = schema.definition("""
    type Address { city: String! }
    type Owner implements Node { id: ID! name: String! address: Address! }
    type Maker { name: String! }
    extend type Pet { owner: Owner ageInDays: Int! }
    extend type Toy { maker: Maker }
    """)

  val adoptions = schema.definition("""
    type Adoption { id: ID! status: String! }
    extend type Query { adoption: Adoption! }
    extend type Adoption { pet: Pet }
    """)

  val rex   = Pet(
    "p1",
    "Rex",
    Species.DOG,
    List(Toy("ball", "m1"), Toy("rope", "m2")),
    Some("Rexy"),
    LocalDate.of(2020, 1, 2),
    Some("o1")
  )
  val tom   = Pet("p2", "Tom", Species.CAT, List(Toy("mouse", "m1")), None, LocalDate.of(2021, 3, 4), None)
  val alice = Owner("o1", "Alice", Address("Leeds"))

  final class Calls {
    val makers = new AtomicInteger(0); val owners = new AtomicInteger(0); val petsById = new AtomicInteger(0)
  }

  def petsSource(calls: Calls) =
    Source[IO]("pets", pets)(
      resolver.root[IO](pets.Query.pets)(_ => IO.pure(List(rex, tom))),
      resolver.root[IO](pets.Query.search)(_ => IO.pure(List[Anything](rex, alice))),
      resolver.root[IO](pets.Query.node)(_ => IO.pure(Option[Anything](alice))),
      resolver.root[IO](pets.Query.count)(_ => IO.pure(2))
    )

  def ownersSource(calls: Calls) =
    Source[IO]("owners", owners)(
      resolver
        .field[IO](owners.Pet.owner)
        .optionalKey((pet: Pet) => pet.ownerId)
        .batch((_, ids: NonEmptyList[String]) =>
          IO { calls.owners.incrementAndGet(); Map("o1" -> alice).filter(e => ids.exists(_ == e._1)) }
        ),
      resolver
        .field[IO](owners.Pet.ageInDays)
        .key((pet: Pet) => pet.born)
        .batch((_, dates: NonEmptyList[LocalDate]) =>
          IO.pure(dates.toList.map(d => d -> (LocalDate.of(2026, 1, 1).toEpochDay - d.toEpochDay).toInt).toMap)
        ),
      // the parent is a Toy nested in a Pet: on the real library this parent is decoded from JSON
      resolver
        .field[IO](owners.Toy.maker)
        .key((toy: Toy) => toy.makerId)
        .batch((_, ids: NonEmptyList[String]) =>
          IO { calls.makers.incrementAndGet(); Map("m1" -> Maker("Acme")).filter(e => ids.exists(_ == e._1)) }
        )
    )

  /** Suspends on the first visit. `petId` is not in the SDL, so the child can only run if the value came back whole. */
  def adoptionsSource(calls: Calls) =
    Source[IO]("adoptions", adoptions)(
      resolver.suspending[IO](adoptions.Query.adoption) { _ =>
        IO.pure(Step.suspend[String]("job-42"): Step[Adoption, String])
      } { (handle: String, payload: Json) =>
        IO.pure(
          Step.complete(
            Adoption("a1", payload.hcursor.get[String]("status").getOrElse("?") + " " + handle, "p2")
          ): Step[Adoption, String]
        )
      },
      resolver
        .field[IO](adoptions.Adoption.pet)
        .key((adoption: Adoption) => adoption.petId)
        .batch((_, ids: NonEmptyList[String]) =>
          IO { calls.petsById.incrementAndGet(); Map("p1" -> rex, "p2" -> tom).filter(e => ids.exists(_ == e._1)) }
        )
    )

  def torpor(calls: Calls): Torpor[IO] =
    Torpor[IO]((petsSource(calls), ownersSource(calls)), objects)

  /** Durable: the compiler asks for a codec for every result type. */
  def durable(calls: Calls): DurableTorpor[IO] =
    Torpor.durable[IO]((petsSource(calls), ownersSource(calls), adoptionsSource(calls)), objects)
}
