package net.andimiller.torpor.macros

import io.circe.{Decoder, Encoder, Json}
import net.andimiller.torpor.core.{Argument, Binding, Bindings, FieldCoordinate, ServerBinding, Value}

import java.time.LocalDate
import scala.compiletime.testing.typeCheckErrors

object BindingFixtures {

  enum Direction { case ASC, DESC }

  final case class Stamp(seconds: Long)

  object Stamp {
    // a codec that marks what it reads, so that a test can tell which codec read a value
    given Decoder[Stamp] = Decoder[Long].map(seconds => Stamp(-seconds))
    given Encoder[Stamp] = Encoder[Long].contramap(_.seconds)
  }

  /** An input object that refers to itself, read by a decoder of the application. */
  final case class Filter(depth: Int)

  object Filter {
    given Decoder[Filter] = Decoder.instance { cursor =>
      cursor.get[Option[Filter]]("not").map(inner => Filter(inner.fold(1)(_.depth + 1)))
    }
  }

  // the bindings of the application, as one value that each fragment takes
  val bindings = Bindings(
    Binding.scalar["Date", LocalDate],
    Binding.scalar["Stamp", Stamp],
    Binding.enumeration["Direction", Direction],
    ServerBinding.input["Filter", Filter]
  )

  // a binding of `ID` is for the fragment that takes it
  val ids = Binding.scalar["ID", Long]

  val common = schema
    .binds(bindings, ids)
    .definition("""
    scalar Date
    scalar Stamp
    enum Direction { ASC DESC }
    input Filter { not: Filter }
    type Query { byId(id: ID!): String }
    """)

  // `campaigns` declares none of the bound types. It takes the same bindings, and it needs no other fragment.
  val campaigns = schema
    .binds(bindings)
    .definition("""
    input DateRange { start: Date end: Date }
    type Campaign { id: ID! }
    extend type Query {
      campaigns(during: DateRange, order: Direction, since: Stamp, where: Filter, id: ID): [Campaign!]!
    }
    """)

  // `reports` reads `DateRange`, an input object with no binding, so it uses the fragment that declares it
  val reports = schema
    .binds(bindings)
    .uses(campaigns)
    .definition("""
    extend type Query { report(during: DateRange!, order: Direction!): String }
    """)

  // bound to vals, so that the types of their arguments have names
  val campaignsField = campaigns.Query.campaigns
  val reportField    = reports.Query.report
}

/** What a binding is, where it can be written, and how a fragment that uses another fragment gets its bindings. */
final class BindingSuite extends munit.FunSuite {
  import BindingFixtures.*

  private inline def compiles(inline code: String): Unit = assertEquals(typeCheckErrors(code).map(_.message), Nil)

  private inline def refused(inline code: String, part: String): Unit = {
    val errors = typeCheckErrors(code).map(_.message)
    assert(errors.exists(_.contains(part)), errors)
  }

  test("a fragment reads a type that it binds as the Scala type") {
    compiles("val f = BindingFixtures.common.Query.byId; def g(args: f.Args): Long = args.id")
  }

  test("a fragment that takes the same Bindings reads each bound type as the same Scala type") {
    compiles(
      """val f = BindingFixtures.campaigns.Query.campaigns
         def g(args: f.Args): (Option[java.time.LocalDate], Option[BindingFixtures.Direction], Option[BindingFixtures.Stamp], Option[BindingFixtures.Filter]) =
           (args.during.flatMap(_.start), args.order, args.since, args.where)"""
    )
  }

  test("uses gives an input object with no binding, and Bindings gives the bound types inside it") {
    compiles(
      """val f = BindingFixtures.reports.Query.report
         def g(args: f.Args): (Option[java.time.LocalDate], BindingFixtures.Direction) = (args.during.start, args.order)"""
    )
  }

  test("a binding of ID is for the fragment that takes it: another fragment reads ID as a String") {
    compiles("val f = BindingFixtures.campaigns.Query.campaigns; def g(args: f.Args): Option[String] = args.id")
  }

  test("a fragment reads its arguments with the bindings that it took, and each binding has its own codec") {
    // a second codec for Stamp, in scope here. The fragment does not look for a codec, so this one is not used.
    given Decoder[Stamp] = Decoder[Long].map(Stamp(_))

    val read = campaigns.readArguments(
      FieldCoordinate("Query", "campaigns"),
      List(
        Argument("during", Value.ObjectValue(List("start" -> Value.StringValue("2024-02-29")))),
        Argument("order", Value.EnumValue("DESC")),
        Argument("since", Value.IntValue(10)),
        Argument("where", Value.ObjectValue(List("not" -> Value.ObjectValue(List("not" -> Value.ObjectValue(Nil))))))
      )
    )
    val args = read.fold(fail(_), _.asInstanceOf[campaignsField.Args])
    assertEquals(args.during.flatMap(_.start), Some(LocalDate.of(2024, 2, 29)))
    assertEquals(args.order, Some(Direction.DESC))
    assertEquals(args.since, Some(Stamp(-10)))
    assertEquals(args.where, Some(Filter(3)))
    assertEquals(args.id, None)
  }

  test("an enumeration is read from an enum value, and from the string that a variable gives") {
    def order(value: Value) =
      reports
        .readArguments(
          FieldCoordinate("Query", "report"),
          List(Argument("during", Value.ObjectValue(Nil)), Argument("order", value))
        )
        .map(_.asInstanceOf[reportField.Args].order)
    assertEquals(order(Value.EnumValue("ASC")), Right(Direction.ASC))
    assertEquals(order(Value.StringValue("DESC")), Right(Direction.DESC))
    assert(order(Value.EnumValue("SIDEWAYS")).left.exists(_.contains("SIDEWAYS is not a value of Direction")))
  }

  test("a binding writes its type: an enumeration by the name of the case, a scalar by its encoder") {
    assertEquals(Binding.enumeration["Direction", Direction].write(Direction.DESC), Json.fromString("DESC"))
    assertEquals(Binding.scalar["Stamp", Stamp].write(Stamp(7)), Json.fromLong(7))
  }

  // ---- what does not compile ----

  test("a custom scalar with no binding does not compile") {
    refused(
      """schema.definition("scalar Date type Query { on(day: Date): String }")""",
      "the scalar Date has no binding"
    )
  }

  test("a custom scalar that is JSON says so with a binding") {
    compiles(
      """schema.binds(Binding.scalar["Raw", io.circe.Json]).definition("scalar Raw type Query { at(raw: Raw): String }")"""
    )
  }

  test("a fragment can take a binding for a type that it does not declare") {
    compiles("""schema.binds(BindingFixtures.bindings).definition("type Query { on(day: Date): String }")""")
  }

  test("uses does not bring bindings: a scalar of a used fragment with no binding here does not compile") {
    refused(
      """schema.uses(BindingFixtures.common).definition("extend type Query { on(day: Date): String }")""",
      "Query.on has an argument of the scalar Date, which has no binding in this fragment"
    )
  }

  test("an argument of a type that the fragment does not know does not compile, and the message gives both fixes") {
    refused(
      """schema.definition("type Query { on(day: Day): String }")""",
      "Query.on has an argument of the type Day, which this fragment does not know. For a scalar, give its binding in schema.binds(…). For an enum or an input object, name the fragment that declares it in schema.uses(…)"
    )
  }

  test("the cases of an enumeration must be the values of the SDL enum") {
    refused(
      """schema.binds(Binding.enumeration["Direction", BindingFixtures.Direction]).definition("enum Direction { ASC DOWN } type Query { v: String }")""",
      "no case for DOWN; no SDL value for DESC"
    )
  }

  test("each kind of binding is for its kind of SDL type") {
    refused(
      """schema.binds(ServerBinding.input["Direction", String]).definition("enum Direction { ASC DESC } type Query { v: String }")""",
      "Direction is a enum, and ServerBinding.input is for an input object"
    )
    refused(
      """schema.binds(Binding.enumeration["Date", BindingFixtures.Direction]).definition("scalar Date type Query { v: String }")""",
      "Binding.enumeration is for an enum"
    )
  }

  test("a type has one binding") {
    refused(
      """schema.binds(Binding.scalar["Date", String], Binding.scalar["Date", java.time.LocalDate]).definition("scalar Date type Query { v: String }")""",
      "Date has 2 bindings"
    )
  }
}
