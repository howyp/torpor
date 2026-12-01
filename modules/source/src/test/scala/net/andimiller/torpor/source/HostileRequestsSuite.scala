package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import net.andimiller.torpor.core.{FieldError, PathSegment, Response, Value}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Planner, Source, Torpor, resolver}

import scala.concurrent.duration.*

object HostileFixture {

  final case class Station(id: String, name: String, next: String)

  // Five stations in a ring: a query can follow `next` with no end
  val stations: List[Station] = (0 until 5).toList.map(i => Station(s"s$i", s"Station $i", s"s${(i + 1) % 5}"))

  val sdl = schema.definition("""
    type Station { id: ID! name: String! }
    extend type Station { next: Station! }
    extend type Query {
      origin: Station!
      echo(text: String!): String!
      double(n: Int!): Int!
      ok: String!
      broken: String
    }
    """)

  // The result type is written here. With `_ => throw …` in the resolver the result type is `Nothing`, and the macro
  // that composes the sources runs out of memory.
  private def broken: IO[Option[String]] = throw new IllegalStateException("thrown outside the effect")

  val torpor: Torpor[IO] = Torpor[IO](
    Source[IO]("network", sdl)(
      (
        resolver.root[IO](sdl.Query.origin)(_ => IO.pure(stations.head)),
        resolver.root[IO](sdl.Query.echo)(args => IO.pure(args.text)),
        resolver.root[IO](sdl.Query.double)(args => IO.pure(args.n * 2)),
        resolver.root[IO](sdl.Query.ok)(_ => IO.pure("ok")),
        // throws while it makes the effect, not inside the effect
        resolver.root[IO](sdl.Query.broken)(_ => broken)
      ),
      resolver
        .field[IO](sdl.Station.next)
        .key((station: Station) => station.next)
        .batch { (_, ids: NonEmptyList[String]) =>
          IO.pure(stations.filter(station => ids.exists(_ == station.id)).map(station => station.id -> station).toMap)
        }
    )
  )

  /** The result of the part of a request that runs on the thread of the caller: the parser, the validation and the
    * planner.
    */
  enum Outcome {
    case Refused(messages: List[String])
    case Accepted(response: IO[Response])
    case Overflowed
  }

  /** A stack overflow is a fatal error to cats-effect, so it is caught here, before an effect can see it. */
  def attempt(
      server: Torpor[IO],
      query: String,
      variables: Map[String, Value] = Map.empty
  ): IO[Outcome] =
    IO.blocking {
      try
        server.query(query, None, variables) match {
          case Left(error)     => Outcome.Refused(error.render.toList)
          case Right(response) => Outcome.Accepted(response)
        }
      catch { case _: StackOverflowError => Outcome.Overflowed }
    }.timeout(20.seconds)
}

/** Requests that are made to break a server: very large, very deep, malformed, or with values of the wrong type. Each
  * one gets an answer or a refusal. None hangs, and none throws.
  */
final class HostileRequestsSuite extends munit.CatsEffectSuite {
  import HostileFixture.*

  private def refused(query: String, variables: Map[String, Value] = Map.empty, server: Torpor[IO] = torpor) =
    attempt(server, query, variables).map {
      case Outcome.Refused(_)  => ()
      case Outcome.Overflowed  => fail("the stack overflowed")
      case Outcome.Accepted(_) => fail("the request was accepted")
    }

  private def refusedWith(text: String, query: String, server: Torpor[IO]) =
    attempt(server, query).map {
      case Outcome.Refused(messages) => assert(messages.exists(_.contains(text)), messages.mkString("\n"))
      case Outcome.Overflowed        => fail("the stack overflowed")
      case Outcome.Accepted(_)       => fail("the request was accepted")
    }

  private def nested(levels: Int): String = "{ origin " + "{ next " * levels + "{ id }" + " }" * levels + " }"

  // ---- requests that are larger than they look ----

  private val limited = torpor.withLimits(Planner.Limits(maxDepth = 20, maxFields = 1000))

  test("fragments that each spread the one before two times are refused at maxFields, and the planner stops") {
    // 16 small fragments are 2^16 fields
    val doubling = (1 to 16).map { k =>
      s"fragment F$k on Station { a: next { ...F${k - 1} } b: next { ...F${k - 1} } }"
    }
    val document = ("{ origin { ...F16 } }" +: "fragment F0 on Station { id }" +: doubling).mkString("\n")
    refusedWith("more than 1000 fields", document, limited)
  }

  test("10 000 aliases of one field are refused at maxFields") {
    refusedWith("more than 1000 fields", (1 to 10000).map(i => s"a$i: ok").mkString("{ ", " ", " }"), limited)
  }

  test("a query that follows a cycle 100 levels deep is refused at maxDepth") {
    refusedWith("exceeds maxDepth 20", nested(100), limited)
  }

  // The default limits are `Limits.none`: a server that sets no limit runs a query of each depth and each size.
  test("a server with no limits set refuses a query 100 levels deep".fail) {
    refused(nested(100))
  }

  // ---- documents that are made to break the parser ----

  test("20 000 nested selection sets are refused, and the stack does not overflow") {
    refused(nested(20000))
  }

  test("a list literal 20 000 levels deep is refused, and the stack does not overflow") {
    refused("{ echo(text: " + "[" * 20000 + "\"x\"" + "]" * 20000 + ") }")
  }

  test("an empty document is refused") {
    refused("")
  }

  test("a document that is only a comment is refused") {
    refused("# nothing")
  }

  test("a string argument of 2 MB comes back as it was sent") {
    val large = "x" * 2000000
    Run(torpor, s"""{ echo(text: "$large") }""").map { response =>
      assertEquals(response.data.hcursor.get[String]("echo").toOption.map(_.length), Some(large.length))
    }
  }

  // ---- variables of the wrong type ----

  private val doubled = "query($n: Int!) { double(n: $n) }"

  test("a variable with a correct value reaches the resolver") {
    torpor.query(doubled, None, Map("n" -> Value.IntValue(21))) match {
      case Left(error)     => fail(error.render.mkString("\n"))
      case Right(response) => response.map(r => assertEquals(r.data.hcursor.get[Int]("double").toOption, Some(42)))
    }
  }

  test("text for an Int variable is refused") {
    refused(doubled, Map("n" -> Value.StringValue("abc")))
  }

  test("an Int variable that does not fit 32 bits is refused") {
    refused(doubled, Map("n" -> Value.IntValue(BigInt("99999999999"))))
  }

  test("null for a non-null variable is refused") {
    refused(doubled, Map("n" -> Value.NullValue))
  }

  // ---- a resolver that does not keep to the rules ----

  test("a root resolver that throws before it gives an effect is a field error, and the other fields stay") {
    Run(torpor, "{ broken ok }").map { response =>
      assertEquals(response.data, Json.obj("broken" -> Json.Null, "ok" -> Json.fromString("ok")))
      assertEquals(
        response.errors.toList,
        List(FieldError("internal error", List(PathSegment.Field("broken")), FieldError.UpstreamUnavailable))
      )
    }
  }

  // ---- meta fields ----

  test("__typename at the root, next to a field that a source resolves") {
    Run(torpor, "{ __typename ok }").map { response =>
      assertEquals(response.data, Json.obj("__typename" -> Json.fromString("Query"), "ok" -> Json.fromString("ok")))
    }
  }

  test("a field that introspection does not have is refused") {
    torpor.query("{ __schema { nothing } }") match {
      case Left(error) => assert(error.render.exists(_.contains("nothing")), error.render.mkString("\n"))
      case Right(_)    => fail("the request was accepted")
    }
  }

  // ---- load ----

  test("200 requests at the same time each get their own answer") {
    (1 to 200).toList
      .parTraverse(i => Run(torpor, s"""{ echo(text: "$i") }""").map(_.data.hcursor.get[String]("echo").toOption))
      .map(answers => assertEquals(answers, (1 to 200).toList.map(i => Some(i.toString))))
  }
}
