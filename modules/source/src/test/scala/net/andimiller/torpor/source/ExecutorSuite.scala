package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.{ACursor, Encoder, Json}
import net.andimiller.torpor.core.{FieldError, PathSegment}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

import java.util.concurrent.atomic.AtomicInteger

object ExecutorFixture {

  /** An opaque id needs one given: the encoder that writes it as the SDL `ID`. */
  opaque type OwnerId = String
  object OwnerId {
    def apply(value: String): OwnerId = value
    given Encoder[OwnerId]            = Encoder.encodeString.contramap[OwnerId](identity)
  }

  final case class Pet(id: String, name: String, species: petsSdl.Species, ownerId: OwnerId)
  final case class Owner(id: OwnerId, name: String, email: String)
  final case class AdoptionReport(species: petsSdl.Species, adoptions: Int)

  val pets: List[Pet] = List(
    Pet("p1", "Rex", "DOG", OwnerId("o1")),
    Pet("p2", "Mochi", "CAT", OwnerId("o1")),
    Pet("p3", "Biscuit", "DOG", OwnerId("o2"))
  )

  val owners: List[Owner] = List(
    Owner(OwnerId("o1"), "Ada", "ada@example.com"),
    Owner(OwnerId("o2"), "Grace", "grace@example.com")
  )

  val petsSdl = schema.definition("""
    enum Species { DOG CAT }
    type Pet { id: ID! name: String! species: Species! }
    extend type Query { pets(species: Species, first: Int = 20): [Pet!]! }
    """)

  val ownersSdl = schema.definition("""
    type Owner { id: ID! name: String! email: String! }
    extend type Pet { owner: Owner }
    """)

  // `Species` is declared by the pets fragment: `$petsSdl` makes the argument typed
  val reportsSdl = schema
    .uses(petsSdl)
    .definition("""
    type AdoptionReport { species: Species! adoptions: Int! }
    extend type Query { adoptionReport(species: Species!): AdoptionReport! }
    """)

  final class Calls {
    val pets       = new AtomicInteger(0)
    val owners     = new AtomicInteger(0)
    val reports    = new AtomicInteger(0)
    val ownersKeys = new AtomicInteger(0)
  }

  final class Backend(ownersFail: Boolean = false, ownersThrow: Boolean = false, omitOwner: Option[OwnerId] = None) {
    val calls = new Calls

    val torpor: Torpor[IO] = Torpor[IO](
      (
        Source[IO]("pets", petsSdl)(
          resolver.root[IO](petsSdl.Query.pets) { args =>
            IO {
              calls.pets.incrementAndGet()
              pets.filter(pet => args.species.forall(_ == pet.species)).take(args.first.getOrElse(20))
            }
          }
        ),
        Source[IO]("owners", ownersSdl)(
          resolver
            .field[IO](ownersSdl.Pet.owner)
            .key((pet: Pet) => pet.ownerId)
            .batch { (_, keys: NonEmptyList[OwnerId]) =>
              if (ownersThrow) throw new RuntimeException("owners service unavailable")
              IO {
                calls.owners.incrementAndGet()
                calls.ownersKeys.set(keys.size)
                if (ownersFail) throw new RuntimeException("owners service unavailable")
                owners
                  .filter(owner => keys.toList.contains(owner.id) && !omitOwner.contains(owner.id))
                  .map(owner => owner.id -> owner)
                  .toMap
              }
            }
        ),
        Source[IO]("reports", reportsSdl)(
          resolver.root[IO](reportsSdl.Query.adoptionReport) { args =>
            IO {
              calls.reports.incrementAndGet()
              AdoptionReport(args.species, 42)
            }
          }
        )
      )
    )
  }
}

/** Code of the application that throws outside a resolver: a key function, a codec, and a value of a class that the
  * composition did not see.
  */
object FailureFixture {
  import net.andimiller.torpor.core.Binding
  import io.circe.Decoder

  final case class Tag(text: String)
  private val tagEncoder: Encoder[Tag] =
    Encoder.encodeString.contramap(tag =>
      if (tag.text == "bad") throw new RuntimeException("no such tag") else tag.text
    )
  val tag                              = Binding.scalar["Tag", Tag](using summon, Decoder.decodeString.map(Tag(_)), tagEncoder)

  final case class Pet(id: String, ownerId: Option[String], tag: Tag, home: Home)
  case class Home(city: String)
  final case class Owner(id: String)

  val petsSdl   = schema
    .binds(tag)
    .definition("""
    scalar Tag
    type Home { city: String! }
    type Pet { id: ID! tag: Tag home: Home }
    extend type Query { pets: [Pet!]! }
    """)
  val ownersSdl = schema.definition("""
    type Owner { id: ID! }
    extend type Pet { owner: Owner }
    extend type Home { keeper: Owner }
    """)

  val pets = List(
    Pet("p1", Some("o1"), Tag("good"), new Home("Leeds")),
    // no owner id, a tag that its codec cannot write, and a home of a class that is not `Home` itself
    Pet("p2", None, Tag("bad"), new Home("York") {})
  )

  val torpor: Torpor[IO] = Torpor[IO](
    (
      Source[IO]("pets", petsSdl)(resolver.root[IO](petsSdl.Query.pets)(_ => IO.pure(pets))),
      Source[IO]("owners", ownersSdl)(
        resolver
          .field[IO](ownersSdl.Pet.owner)
          .key((pet: Pet) => pet.ownerId.get)
          .batch((_, ids: NonEmptyList[String]) => IO.pure(ids.toList.map(id => id -> Owner(id)).toMap)),
        resolver
          .field[IO](ownersSdl.Home.keeper)
          .key((home: Home) => home.city)
          .batch((_, cities: NonEmptyList[String]) => IO.pure(cities.toList.map(city => city -> Owner(city)).toMap))
      )
    )
  )
}

final class ExecutorSuite extends munit.CatsEffectSuite {
  import ExecutorFixture.*

  private def second(field: String) = List(PathSegment.Field("pets"), PathSegment.Index(1), PathSegment.Field(field))

  test("a key function that throws for one parent is an error at that position, and the others have their values") {
    Run(FailureFixture.torpor, "{ pets { id owner { id } } }").map { response =>
      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downN(0).downField("owner").get[String]("id").toOption, Some("o1"))
      assert(pets.downN(1).downField("owner").focus.contains(Json.Null))
      assertEquals(response.errors.toList, List(FieldError("internal error", second("owner"), "UPSTREAM_UNAVAILABLE")))
    }
  }

  test("a codec that throws for one value is an error at that position, and the others have their values") {
    Run(FailureFixture.torpor, "{ pets { id tag } }").map { response =>
      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downN(0).get[String]("tag").toOption, Some("good"))
      assert(pets.downN(1).downField("tag").focus.contains(Json.Null))
      assertEquals(pets.downN(1).get[String]("id").toOption, Some("p2"))
      assertEquals(response.errors.toList, List(FieldError("internal error", second("tag"), "UPSTREAM_UNAVAILABLE")))
    }
  }

  test("a node under a value that has no accessors runs for the other values, and the error is there one time") {
    Run(FailureFixture.torpor, "{ pets { id home { city keeper { id } } } }").map { response =>
      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downN(0).downField("home").downField("keeper").get[String]("id").toOption, Some("Leeds"))
      assert(pets.downN(1).downField("home").focus.contains(Json.Null))
      assertEquals(response.errors.toList, List(FieldError("internal error", second("home"), "UPSTREAM_UNAVAILABLE")))
    }
  }

  test("a value of a class that has no accessors is an error at that position, and the others have their values") {
    Run(FailureFixture.torpor, "{ pets { id home { city } } }").map { response =>
      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downN(0).downField("home").get[String]("city").toOption, Some("Leeds"))
      assert(pets.downN(1).downField("home").focus.contains(Json.Null))
      assertEquals(response.errors.toList, List(FieldError("internal error", second("home"), "UPSTREAM_UNAVAILABLE")))
    }
  }

  private def fieldNames(cursor: ACursor): List[String] = cursor.keys.map(_.toList).getOrElse(Nil)

  private val ownerOfFirst = List(PathSegment.Field("pets"), PathSegment.Index(0), PathSegment.Field("owner"))

  test("one call for each node, with each key one time") {
    val fixture = new Backend
    Run(fixture.torpor, "{ pets { name owner { name email } } }").map { response =>
      assertEquals(fixture.calls.pets.get, 1)
      assertEquals(fixture.calls.owners.get, 1)
      assertEquals(fixture.calls.ownersKeys.get, 2, "three pets share two owners, so two keys go to the batch")

      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downArray.get[String]("name").toOption, Some("Rex"))
      assertEquals(pets.downArray.downField("owner").get[String]("name").toOption, Some("Ada"))
      assertEquals(pets.downN(2).downField("owner").get[String]("name").toOption, Some("Grace"))
      assert(response.errors.isEmpty)
    }
  }

  test("only the selected fields are written, and an opaque id is written with its encoder") {
    Run(new Backend().torpor, "{ pets { owner { id } } }").map { response =>
      val pet = response.data.hcursor.downField("pets").downArray
      assertEquals(fieldNames(pet), List("owner"))
      assertEquals(pet.downField("owner").focus, Some(Json.obj("id" -> Json.fromString("o1"))))
    }
  }

  test("an alias is the key in the response") {
    Run(new Backend().torpor, "{ dogs: pets(species: DOG) { name } }").map { response =>
      assertEquals(fieldNames(response.data.hcursor), List("dogs"))
      assertEquals(
        response.data.hcursor.downField("dogs").values.map(_.flatMap(_.hcursor.get[String]("name").toOption).toList),
        Some(List("Rex", "Biscuit"))
      )
    }
  }

  test("two root fields are both resolved in one run") {
    val fixture = new Backend
    Run(fixture.torpor, "{ pets { name } adoptionReport(species: DOG) { species adoptions } }").map { response =>
      assertEquals(fixture.calls.pets.get, 1)
      assertEquals(fixture.calls.reports.get, 1)
      assertEquals(
        response.data.hcursor.downField("adoptionReport").focus,
        Some(Json.obj("species" -> Json.fromString("DOG"), "adoptions" -> Json.fromInt(42)))
      )
    }
  }

  test("a backend failure is a field error at each path, with the other data") {
    val fixture = new Backend(ownersFail = true)
    Run(fixture.torpor, "{ pets { name owner { name } } }").map { response =>
      assertEquals(fixture.calls.owners.get, 1)

      val pets = response.data.hcursor.downField("pets")
      assertEquals(pets.downArray.get[String]("name").toOption, Some("Rex"))
      assert(pets.downArray.downField("owner").focus.contains(Json.Null))

      val errors = response.errors.toList
      assertEquals(errors.size, 3, "one error for each pet")
      assertEquals(errors.head.path, ownerOfFirst)
      assertEquals(errors.head.code, FieldError.UpstreamUnavailable)
      assertEquals(errors.head.message, "internal error", "the default hides the message of the failure")

      val json = response.toJson
      assertEquals(fieldNames(json.hcursor).sorted, List("data", "errors"))
      assertEquals(
        json.hcursor.downField("errors").downArray.get[List[Json]]("path").toOption.map(_.map(_.noSpaces)),
        Some(List("\"pets\"", "0", "\"owner\""))
      )
    }
  }

  test("a key with no result is an error at that position, and the run continues") {
    val fixture = new Backend(omitOwner = Some(OwnerId("o2")))
    Run(fixture.torpor, "{ pets { name owner { name } } }").map { response =>
      val errors = response.errors.toList
      assertEquals(errors.map(_.code), List(FieldError.MissingKey))
      assertEquals(errors.head.path, List(PathSegment.Field("pets"), PathSegment.Index(2), PathSegment.Field("owner")))

      val pets = response.data.hcursor.downField("pets")
      assert(pets.downN(2).downField("owner").focus.contains(Json.Null))
      assertEquals(pets.downArray.downField("owner").get[String]("name").toOption, Some("Ada"))
    }
  }

  test("a resolver that throws before it gives an effect is a field error, and the run continues") {
    val fixture = new Backend(ownersThrow = true)
    Run(fixture.torpor, "{ pets { name owner { name } } }").map { response =>
      val errors = response.errors.toList
      assertEquals(errors.size, 3, "one error for each pet")
      assertEquals(errors.head.path, ownerOfFirst)
      assert(errors.forall(_.code == FieldError.UpstreamUnavailable))
      assert(errors.forall(_.message == "internal error"))
      assertEquals(response.data.hcursor.downField("pets").downArray.get[String]("name").toOption, Some("Rex"))
    }
  }

  test("an argument of the wrong type refuses the request, and no resolver runs") {
    val fixture = new Backend
    fixture.torpor.query("""{ pets(first: "not-a-number") { name } }""") match {
      case Left(error) =>
        assert(error.render.exists(_.contains("Int value expected")), error.render.mkString("\n"))
        assertEquals(fixture.calls.pets.get, 0)
      case Right(_)    => fail("expected the request to be refused")
    }
  }

  test("an argument reaches its resolver with the type that the SDL gives it") {
    Run(new Backend().torpor, "{ pets(first: 1) { name } }").map { response =>
      assertEquals(
        response.data.hcursor.downField("pets").values.map(_.flatMap(_.hcursor.get[String]("name").toOption).toList),
        Some(List("Rex"))
      )
    }
  }
}
