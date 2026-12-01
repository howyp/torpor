package net.andimiller.torpor.source

import cats.effect.IO
import net.andimiller.torpor.core.{Argument, InvalidInputException, Resolver, Value}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{FieldResolver, resolver}

/** One root resolver, without a server: the SDL gives the type of its arguments, and its result stays a Scala value. */
final class RootResolverSuite extends munit.CatsEffectSuite {

  private val sdl  =
    schema.definition(
      """extend type Query { pets(species: String, first: Int, exact: Boolean! = false): [String!]! }"""
    )
  private val pets = sdl.Query.pets

  // a source gives each resolver the reader of its fragment; with no source, the test does the same
  private def run(resolver: FieldResolver[IO, ?], arguments: Argument*): IO[Any] = {
    val read = (written: List[Argument]) =>
      sdl
        .readArguments(resolver.field, written)
        .fold(why => throw new InvalidInputException(s"${resolver.field.render}: $why"), identity)
    resolver.make(read) match {
      case Resolver.Root(run) => run(arguments.toList)
      case other              => IO(fail(s"${resolver.field.render} is $other, not a root resolver"))
    }
  }

  test("the SDL gives the type of each argument") {
    val entry = resolver.root[IO](pets)(args => IO(args.species.toList ++ args.first.map(_.toString)))

    // the planner fills in a default, so a call with no planner gives each non-null argument
    run(
      entry,
      Argument("species", Value.StringValue("DOG")),
      Argument("first", Value.IntValue(2)),
      Argument("exact", Value.BooleanValue(false))
    ).map(result => assertEquals(result, List("DOG", "2")))
  }

  test("a nullable argument that is absent is None") {
    val entry = resolver.root[IO](pets)(args => IO(args.species.isEmpty && args.first.isEmpty))
    run(entry, Argument("exact", Value.BooleanValue(false))).map(result => assertEquals(result, true))
  }

  test("the result is the Scala value that the resolver gave, not JSON") {
    final case class Marker(value: Int)
    val marker = Marker(1)
    val entry  = resolver.root[IO](pets)(_ => IO.pure(marker))
    run(entry, Argument("exact", Value.BooleanValue(true))).map(result => assert(result.asInstanceOf[AnyRef] eq marker))
  }

  test("arguments that do not fit the SDL type are invalid input") {
    val entry = resolver.root[IO](pets)(args => IO(args.first))
    IO.defer(run(entry, Argument("first", Value.StringValue("two")))).attempt.map {
      case Left(error: InvalidInputException) => assert(error.getMessage.contains("Query.pets"), error.getMessage)
      case other                              => fail(s"expected invalid input, got $other")
    }
  }
}
