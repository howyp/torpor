package net.andimiller.torpor.source.examples

import io.circe.parser.parse

import scala.compiletime.testing.typeCheckErrors

final class SharedTypesSuite extends munit.CatsEffectSuite {

  test("arguments of types that another fragment declares are typed") {
    SharedTypes.torpor.query(
      """{ things(size: {from: 2}, colour: RED) { size colour } all: things { size } }"""
    ) match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            Right(response.toJson),
            parse("""{"data":{"things":[{"size":9,"colour":"RED"}],"all":[{"size":1},{"size":5},{"size":9}]}}""")
          )
        }
    }
  }

  test("the types of the other fragment are checked where they are used") {
    assert(typeCheckErrors("""val c: SharedTypes.things.Colour = "GREEN" """).nonEmpty)
    assert(typeCheckErrors("""def f(r: SharedTypes.things.Range) = r.nope""").exists(_.message.contains("nope")))
  }
}
