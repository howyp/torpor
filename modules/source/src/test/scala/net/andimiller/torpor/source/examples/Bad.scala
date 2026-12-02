package net.andimiller.torpor.source.examples

import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** Sources that are wrong. Each compiles by itself; composing them must not. */
object Bad {
  val pets   = schema.definition("""
    type Pet { id: ID! name: String! tags: [String!]! }
    extend type Query { pets: [Pet!]! }
    """)
  val owners = schema.definition("""
    type Owner { name: String! }
    extend type Pet { owner: Owner }
    """)
  val clash  = schema.definition("""
    type Pet { colour: String }
    """)

  final case class Pet(id: String, name: String, tags: List[String], ownerId: String)
  final case class Owner(name: String)
  final case class WrongName(id: String, petName: String, tags: List[String])
  final case class WrongNull(id: String, name: Option[String], tags: List[String])
  final case class WrongList(id: String, name: String, tags: String)
  final case class WrongLeaf(id: String, name: Int, tags: List[String])
  final case class HiddenName(id: String, tags: List[String]) {
    private def name: String = "Rex"
  }
  final case class ListForLeaf(id: String, name: List[String], tags: List[String])
  // a domain type that an encoder writes as a String: this one is right
  final case class PetName(first: String, last: String)
  object PetName                                              { given io.circe.Encoder[PetName] = io.circe.Encoder[String].contramap(n => s"${n.first} ${n.last}") }
  final case class DomainLeaf(id: String, name: PetName, tags: List[String], ownerId: String)
  final case class NoCodec(id: String, name: String, tags: List[String])
  final class NotACaseClass(val id: String, val name: String, val tags: List[String])

  def petsAs[B](value: B) = Source[IO]("pets", pets)(resolver.root[IO](pets.Query.pets)(_ => IO.pure(List(value))))

  val good          = petsAs(Pet("1", "Rex", Nil, "o1"))
  val wrongName     = petsAs(WrongName("1", "Rex", Nil))
  val wrongNull     = petsAs(WrongNull("1", None, Nil))
  val wrongList     = petsAs(WrongList("1", "Rex", ""))
  val wrongLeaf     = petsAs(WrongLeaf("1", 1, Nil))
  val hiddenName    = petsAs(HiddenName("1", Nil))
  val listForLeaf   = petsAs(ListForLeaf("1", Nil, Nil))
  val domainLeaf    = petsAs(DomainLeaf("1", PetName("Rex", "Barker"), Nil, "o1"))
  val notACaseClass = petsAs(new NotACaseClass("1", "Rex", Nil))
  val notAList      = Source[IO]("pets", pets)(resolver.root[IO](pets.Query.pets)(_ => IO.pure(Pet("1", "Rex", Nil, "o1"))))
  val noResolver    = Source[IO]("pets", pets)
  val noCodec       = petsAs(NoCodec("1", "Rex", Nil))

  val ownersGood      = Source[IO]("owners", owners)(
    resolver
      .field[IO](owners.Pet.owner)
      .key((pet: Pet) => pet.ownerId)
      .batch((_, ids: NonEmptyList[String]) => IO.pure(Map.empty[String, Owner]))
  )
  // reads the parent as an Owner, but Pet values are Pet
  val ownersWrongLink = Source[IO]("owners", owners)(
    resolver
      .field[IO](owners.Pet.owner)
      .key((owner: Owner) => owner.name)
      .batch((_, ids: NonEmptyList[String]) => IO.pure(Map.empty[String, Owner]))
  )
  val clashSource     = Source[IO]("clash", clash)

  // the resolver for `Query.pets` is in a source that does not declare the field
  val other       = schema.definition("""
    type Other { id: ID! }
    """)
  val wrongSource = Source[IO]("other", other)(resolver.root[IO](pets.Query.pets)(_ => IO.pure(List.empty[Pet])))

  // two classes that fit nothing, in one source: two mistakes
  val twoMistakes = Source[IO]("pets", pets)(
    resolver.root[IO](pets.Query.pets)(_ => IO.pure(List(WrongName("1", "Rex", Nil))))
  )
  val ownersTwo   = Source[IO]("owners", owners)(
    resolver
      .field[IO](owners.Pet.owner)
      .key((pet: WrongName) => pet.id)
      .batch((_, ids: NonEmptyList[String]) => IO.pure(Map.empty[String, Int]))
  )

  // a class that says it is one type, returned as another
  val boxes = schema.definition("""
    type IntBox { value: Int! }
    type TextBox { value: String! }
    union AnyBox = IntBox | TextBox
    extend type Query { ints: IntBox! texts: TextBox! any: AnyBox }
    """)
  final case class Wrapper[A](value: A) {
    def __typename: "IntBox" = "IntBox"
  }
  val typenameOfOther = Source[IO]("boxes", boxes)(
    resolver.root[IO](boxes.Query.ints)(_ => IO.pure(Wrapper(1))),
    resolver.root[IO](boxes.Query.texts)(_ => IO.pure(Wrapper("a"))),
    resolver.root[IO](boxes.Query.any)(_ => IO.pure(Option.empty[Wrapper[Int]]))
  )

  // classes that are values of a union, with a `__typename` that is absent, not a member, or not a literal
  val shapes = schema.definition("""
    type Square { side: Int! }
    type Circle { radius: Int! }
    union Shape = Square | Circle
    extend type Query { shape: Shape }
    """)
  final case class Square(side: Int)
  final case class Circle(radius: Int) {
    def __typename: "Circle" = "Circle"
  }
  final case class Triangle(side: Int) {
    def __typename: "Triangle" = "Triangle"
  }
  final case class Ring(radius: Int)   {
    def __typename: String = "Circle"
  }
  val noTypename = Source[IO]("shapes", shapes)(
    resolver.root[IO](shapes.Query.shape)(_ => IO.pure(Option.empty[Square | Circle]))
  )
  val typenameNotMember  = Source[IO]("shapes", shapes)(
    resolver.root[IO](shapes.Query.shape)(_ => IO.pure(Option.empty[Circle | Triangle]))
  )
  val typenameNotLiteral = Source[IO]("shapes", shapes)(
    resolver.root[IO](shapes.Query.shape)(_ => IO.pure(Option.empty[Ring]))
  )

  // an interface's resolver serves `Tagged.label`, and the source gives `Tagged.label` a resolver too
  val labels      = schema.definition("""
    interface Labelled { id: ID! }
    extend interface Labelled { label: String! }
    type Tagged implements Labelled { id: ID! }
    extend type Tagged { label: String! }
    extend type Query { tagged: [Tagged!]! }
    """)
  final case class Tagged(id: String)
  val servedTwice = Source[IO]("labels", labels)(
    resolver.root[IO](labels.Query.tagged)(_ => IO.pure(List(Tagged("t1")))),
    resolver
      .field[IO](labels.Labelled.label)
      .key((tagged: Tagged) => tagged.id)
      .batch((_, ids: NonEmptyList[String]) => IO.pure(ids.toList.map(_ -> "label").toMap)),
    resolver
      .field[IO](labels.Tagged.label)
      .key((tagged: Tagged) => tagged.id)
      .batch((_, ids: NonEmptyList[String]) => IO.pure(ids.toList.map(_ -> "own").toMap))
  )
}
