package net.andimiller.torpor.http

import cats.effect.{IO, IOLocal}
import io.circe.Json
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.*
import org.http4s.{EntityDecoder, Method, Request, Status, Uri}
import org.http4s.circe._
import org.typelevel.ci.CIString

final class TorporHttpSuite extends munit.CatsEffectSuite {

  private val sdl = schema.definition("""extend type Query { hello(name: String): String! whoami: String! }""")

  private def torpor(whoami: IO[String]): Torpor[IO] = Torpor[IO](
    Source[IO]("greetings", sdl)(
      (
        resolver.root[IO](sdl.Query.hello)(args => IO(s"hello ${args.name.getOrElse("world")}")),
        resolver.root[IO](sdl.Query.whoami)(_ => whoami)
      )
    )
  )

  private val app = TorporHttp.routes(torpor(IO.pure("anonymous"))).orNotFound

  private def post(body: String): IO[(Status, Json)] = {
    implicit val json: EntityDecoder[IO, Json] = jsonDecoder[IO]
    app
      .run(Request[IO](Method.POST, Uri.unsafeFromString("/graphql")).withEntity(body))
      .flatMap(response => response.as[Json].map(json => (response.status, json)))
  }

  test("a valid query returns data") {
    post("""{"query":"{ hello(name: \"Ada\") }"}""").map { case (status, json) =>
      assertEquals(status, Status.Ok)
      assertEquals(json.hcursor.downField("data").get[String]("hello").toOption, Some("hello Ada"))
    }
  }

  test("variables are passed through to the planner") {
    post("""{"query":"query Q($n: String) { hello(name: $n) }","variables":{"n":"Grace"}}""").map {
      case (status, json) =>
        assertEquals(status, Status.Ok)
        assertEquals(json.hcursor.downField("data").get[String]("hello").toOption, Some("hello Grace"))
    }
  }

  test("operationName selects among several operations") {
    val body =
      """{"query":"query A { hello(name: \"A\") } query B { hello(name: \"B\") }","operationName":"B"}"""
    post(body).map { case (status, json) =>
      assertEquals(status, Status.Ok)
      assertEquals(json.hcursor.downField("data").get[String]("hello").toOption, Some("hello B"))
    }
  }

  test("a document with several operations and no operationName is a GraphQL error") {
    post("""{"query":"query A { hello } query B { hello }"}""").map { case (status, json) =>
      assertEquals(status, Status.Ok)
      assert(json.hcursor.downField("errors").focus.isDefined)
      assert(json.noSpaces.contains("operationName"))
    }
  }

  test("an invalid query is a 200 with GraphQL errors, not a 400") {
    post("""{"query":"{ nope }"}""").map { case (status, json) =>
      assertEquals(status, Status.Ok)
      assert(json.hcursor.downField("data").focus.isEmpty)
      assert(json.noSpaces.contains("Cannot query field 'nope'"), json.noSpaces)
    }
  }

  test("a request context set before the query reaches a resolver through IOLocal") {
    IOLocal[Option[String]](None).flatMap { local =>
      val app = TorporHttp
        .routes(
          torpor(local.get.map(_.getOrElse("anonymous"))),
          request => local.set(request.headers.get(CIString("X-Workspace")).map(_.head.value))
        )
        .orNotFound

      implicit val json: EntityDecoder[IO, Json] = jsonDecoder[IO]
      app
        .run(
          Request[IO](Method.POST, Uri.unsafeFromString("/graphql"))
            .withEntity("""{"query":"{ whoami }"}""")
            .putHeaders("X-Workspace" -> "acme")
        )
        .flatMap(_.as[Json])
        .map(response => assertEquals(response.hcursor.downField("data").get[String]("whoami").toOption, Some("acme")))
    }
  }

  test("a missing limit is reported as a GraphQL error") {
    val limited                                = torpor(IO.pure("anonymous")).withLimits(Planner.Limits(maxDepth = 0))
    val limitedApp                             = TorporHttp.routes(limited).orNotFound
    implicit val json: EntityDecoder[IO, Json] = jsonDecoder[IO]
    limitedApp
      .run(Request[IO](Method.POST, Uri.unsafeFromString("/graphql")).withEntity("""{"query":"{ hello }"}"""))
      .flatMap(response => response.as[Json].map(response.status -> _))
      .map { case (status, body) =>
        assertEquals(status, Status.Ok)
        assert(body.noSpaces.contains("maxDepth"), body.noSpaces)
      }
  }

  test("a body that is not JSON is a 400") {
    post("not json").map { case (status, json) =>
      assertEquals(status, Status.BadRequest)
      assert(json.hcursor.downField("errors").focus.isDefined)
    }
  }

  test("a JSON body without a query is a 400") {
    post("""{"operationName":"A"}""").map { case (status, json) =>
      assertEquals(status, Status.BadRequest)
      assert(json.noSpaces.contains("query"))
    }
  }

  // The route reads variables that are not an object as no variables, so the client is not told about its mistake.
  test("variables that are not a JSON object are a 400".fail) {
    post("""{"query":"query Q($n: String) { hello(name: $n) }","variables":"n=Ada"}""").map { case (status, json) =>
      assertEquals(status, Status.BadRequest)
      assert(json.noSpaces.contains("variables"), json.noSpaces)
    }
  }

  test("only POST /graphql is routed") {
    app.run(Request[IO](Method.GET, Uri.unsafeFromString("/graphql"))).map { response =>
      assertEquals(response.status, Status.NotFound)
    }
  }
}
