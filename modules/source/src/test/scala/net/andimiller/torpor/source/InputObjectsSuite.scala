package net.andimiller.torpor.source

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import net.andimiller.torpor.core.{Binding, FieldError, PathSegment}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

import java.time.Instant
import scala.util.Try

object InputObjectsFixture {

  given Decoder[Instant] =
    Decoder.decodeString.emap(s => Try(Instant.parse(s)).toEither.left.map(_ => s"not an ISO instant: $s"))
  given Encoder[Instant] = Encoder.encodeString.contramap(_.toString)

  // each custom scalar has a binding; `Json` is JSON as it is
  val sdl = schema
    .binds(Binding.scalar["Instant", Instant], Binding.scalar["Json", Json])
    .definition("""
    scalar Instant
    scalar Json
    input FlagFilter { key: String!, value: Boolean! }
    input OrganizationFilters { hasFlags: [FlagFilter!], limit: Int = 5, active: Boolean, parent: ID, flag: FlagFilter }
    type Organization { id: ID! config: Json createdAt: Instant }
    extend type Query {
      organizations(filters: OrganizationFilters): [Organization!]!
      at(instant: Instant): String
    }
    """)

  final case class Organization(id: String, config: Option[Json], createdAt: Option[Instant])

  // the input object is a type of the fragment: no case class for it
  def describe(filters: sdl.OrganizationFilters): String =
    s"limit-${filters.limit.getOrElse(-1)}-flags-${filters.hasFlags.toList.flatten.map(_.key).mkString(",")}"

  val torpor: Torpor[IO] = Torpor[IO](
    Source[IO]("organizations", sdl)(
      (
        resolver.root[IO](sdl.Query.organizations) { args =>
          IO.pure(
            List(
              Organization(
                id = args.filters.map(describe).getOrElse("no-filters"),
                config = Some(Json.obj("nested" -> Json.obj("x" -> Json.fromInt(1)))),
                createdAt = Some(Instant.parse("2024-01-01T00:00:00Z"))
              )
            )
          )
        },
        resolver.root[IO](sdl.Query.at)(args => IO.pure(Option(args.instant.map(_.toString).getOrElse("none"))))
      )
    )
  )
}

/** Input objects, defaults, the built-in scalars, and a custom scalar that fails with `INVALID_INPUT`. */
final class InputObjectsSuite extends munit.CatsEffectSuite {
  import InputObjectsFixture.*

  private def firstId(query: String): IO[Option[String]] =
    Run(torpor, query).map { response =>
      assertEquals(response.errors.toList, Nil)
      response.data.hcursor.downField("organizations").downArray.get[String]("id").toOption
    }

  private def refused(query: String, message: String): Unit =
    torpor.query(query) match {
      case Left(error) => assert(error.render.exists(_.contains(message)), error.render.mkString("\n"))
      case Right(_)    => fail("expected the request to be refused")
    }

  test("an input object inside an input object is typed, and a default is filled in") {
    firstId("""{ organizations(filters: { hasFlags: [{ key: "a", value: true }] }) { id } }""")
      .map(assertEquals(_, Some("limit-5-flags-a")))
  }

  test("a custom scalar with no binding is JSON, and a bound scalar is written with its encoder") {
    Run(torpor, "{ organizations { id config createdAt } }").map { response =>
      val organization = response.data.hcursor.downField("organizations").downArray
      assertEquals(organization.get[String]("id").toOption, Some("no-filters"))
      assertEquals(organization.downField("config").focus, Some(Json.obj("nested" -> Json.obj("x" -> Json.fromInt(1)))))
      assertEquals(organization.get[String]("createdAt").toOption, Some("2024-01-01T00:00:00Z"))
    }
  }

  test("the nullable fields of an input object can be absent, for each type") {
    firstId("{ organizations(filters: {}) { id } }").map(assertEquals(_, Some("limit-5-flags-")))
  }

  test("the nullable fields of an input object can be null, for each type") {
    firstId("{ organizations(filters: { hasFlags: null, active: null, parent: null, flag: null }) { id } }")
      .map(assertEquals(_, Some("limit-5-flags-")))
  }

  test("an input field that the SDL does not have refuses the request") {
    refused("{ organizations(filters: { nope: 1 }) { id } }", "'nope' is not defined by type 'OrganizationFilters'")
  }

  test("an absent non-null field inside an input object refuses the request") {
    refused(
      """{ organizations(filters: { hasFlags: [{ key: "a" }] }) { id } }""",
      "'FlagFilter.value' of required type 'Boolean!' was not provided"
    )
  }

  test("an Int that does not fit 32 bits refuses the request") {
    refused("{ organizations(filters: { limit: 99999999999 }) { id } }", "too big to fit in Int")
  }

  test("a custom scalar that its decoder rejects is INVALID_INPUT at the path of the field") {
    Run(torpor, """{ at(instant: "not-a-time") }""").map { response =>
      assert(response.data.hcursor.downField("at").focus.contains(Json.Null))
      val errors = response.errors.toList
      assertEquals(errors.map(_.code), List(FieldError.InvalidInput))
      assertEquals(errors.head.path, List(PathSegment.Field("at")))
      assert(errors.head.message.contains("not an ISO instant"), errors.head.message)
    }
  }

  test("a root field that is a nullable scalar can be absent") {
    Run(torpor, "{ at }").map { response =>
      assertEquals(response.data.hcursor.get[String]("at").toOption, Some("none"))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("a custom scalar in a variable reaches the resolver as its Scala type") {
    val variables = Map("t" -> net.andimiller.torpor.core.Value.StringValue("2024-01-01T00:00:00Z"))
    torpor.query("query Q($t: Instant) { at(instant: $t) }", None, variables) match {
      case Left(error)     => fail(error.render.mkString("\n"))
      case Right(response) =>
        response.map { response =>
          assertEquals(response.errors.toList, Nil)
          assertEquals(response.data.hcursor.get[String]("at").toOption, Some("2024-01-01T00:00:00Z"))
        }
    }
  }

  test("a valid custom scalar reaches the resolver as its Scala type") {
    Run(torpor, """{ at(instant: "2024-01-01T00:00:00Z") }""").map { response =>
      assertEquals(response.data.hcursor.get[String]("at").toOption, Some("2024-01-01T00:00:00Z"))
    }
  }
}
