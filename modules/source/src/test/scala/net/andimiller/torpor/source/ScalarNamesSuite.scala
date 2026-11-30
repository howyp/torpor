package net.andimiller.torpor.source

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import net.andimiller.torpor.core.Binding
import net.andimiller.torpor.macros.schema

object ScalarNamesFixture {

  final case class Count(value: Long)

  // the codec of the binding takes a string of digits, which no number scalar does
  val count = {
    given Decoder[Count] = Decoder[String].emap(_.toLongOption.map(Count(_)).toRight("not a count"))
    given Encoder[Count] = Encoder[String].contramap(_.value.toString)
    Binding.scalar["Long", Count]
  }

  val sdl = schema
    .binds(count)
    .definition("""
    scalar Long
    extend type Query { double(count: Long!): Long! }
    """)

  val torpor: Torpor[IO] = Torpor[IO](
    Source[IO]("counts", sdl)(resolver.root[IO](sdl.Query.double)(args => IO.pure(Count(args.count.value * 2))))
  )
}

/** Sangria has scalars that the specification does not have: `Long`, `BigInt`, `BigDecimal`. In Torpor, a scalar with
  * one of these names is a custom scalar like each other.
  */
final class ScalarNamesSuite extends munit.CatsEffectSuite {
  import ScalarNamesFixture.*

  test("a scalar named Long is in the rendered schema") {
    assert(torpor.schema.render.linesIterator.contains("scalar Long"), torpor.schema.render)
  }

  test("a scalar named Long is read and written by its binding, not as a number") {
    Run(torpor, """{ double(count: "21") }""").map { response =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(response.data.hcursor.downField("double").focus, Some(Json.fromString("42")))
    }
  }

  test("a scalar named Long is in introspection") {
    Run(torpor, """{ __type(name: "Long") { kind name } }""").map { response =>
      assertEquals(
        response.data.hcursor.downField("__type").focus,
        Some(Json.obj("kind" -> Json.fromString("SCALAR"), "name" -> Json.fromString("Long")))
      )
    }
  }
}
