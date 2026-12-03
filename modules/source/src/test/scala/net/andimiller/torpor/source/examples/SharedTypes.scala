package net.andimiller.torpor.source.examples

import cats.effect.IO
import net.andimiller.torpor.core.ObjectType
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** One fragment declares an input object and an enum. Another fragment takes them as arguments, and its resolver gets
  * them typed, not as raw JSON.
  */
object SharedTypes {

  val common = schema.definition("""
    input Range { from: Int to: Int }
    enum Colour { RED BLUE }
    """)

  val things = schema
    .uses(common)
    .definition("""
    type Thing { size: Int! colour: Colour! }
    extend type Query { things(size: Range, colour: Colour): [Thing!]! }
    """)

  // a result field of an enum has the type that the fragment gives the enum: one of its values
  final case class Thing(size: Int, colour: things.Colour)

  // Optional for an object type: with it, an incremental build compiles the composition again when Thing changes
  val thing = ObjectType["Thing", Thing]

  val all = List(Thing(1, "RED"), Thing(5, "BLUE"), Thing(9, "RED"))

  // `things.Range` and `things.Colour` name the types of the other fragment, as this fragment's arguments read them
  def inRange(range: things.Range, size: Int): Boolean = range.from.forall(_ <= size) && range.to.forall(_ >= size)

  def isColour(colour: things.Colour, thing: Thing): Boolean = thing.colour == colour

  val torpor: Torpor[IO] = Torpor[IO](
    (
      Source[IO]("common", common),
      Source[IO]("things", things)(
        resolver.root[IO](things.Query.things) { args =>
          IO.pure(
            all.filter(thing => args.size.forall(inRange(_, thing.size)) && args.colour.forall(isColour(_, thing)))
          )
        }
      )
    ),
    thing
  )
}
