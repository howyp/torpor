package net.andimiller.torpor.source

import cats.effect.IO
import net.andimiller.torpor.core.{Argument, Resolver, Value}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{FieldResolver, resolver}

/** One root resolver, without a server: the SDL gives the type of its arguments, and its result stays a Scala value. */
final class RootResolverSuite extends munit.CatsEffectSuite {

  private val sdl  =
    schema.definition(
      """extend type Query { pets(species: String, first: Int, exact: Boolean! = false): [String!]! }"""
    )
  private val pets = sdl.Query.pets

  // the planner reads the arguments with the fragment of the source; with no planner, the test does the same
  private def run(entry: FieldResolver[IO, ?], arguments: Argument*): IO[Any] =
    (sdl.readArguments(entry.field, arguments.toList), entry.resolver) match {
      case (Right(read), Resolver.Root(run)) => run(read)
      case (Left(why), _)                    => IO(fail(s"${entry.field.render}: $why"))
      case (_, other)                        => IO(fail(s"${entry.field.render} is $other, not a root resolver"))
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

  test("arguments that do not fit the SDL type are refused by the fragment, before the resolver") {
    val refused = sdl.readArguments(pets, List(Argument("first", Value.StringValue("two"))))
    assert(refused.isLeft, refused.toString)
  }
}
