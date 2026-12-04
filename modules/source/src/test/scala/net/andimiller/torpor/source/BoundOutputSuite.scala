package net.andimiller.torpor.source

import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import io.circe.parser.parse
import net.andimiller.torpor.core.{Binding, Bindings, ServerBinding}
import net.andimiller.torpor.macros.schema

import scala.compiletime.testing.typeCheckErrors

object BoundOutputFixture {

  enum Mood { case HAPPY, SAD }

  final case class Stamp(seconds: Long)

  object Stamp {
    // the codec of the binding writes the seconds
    given Decoder[Stamp] = Decoder[Long].map(Stamp(_))
    given Encoder[Stamp] = Encoder[Long].contramap(_.seconds)
  }

  // `Mood` has no circe codec: the binding reads and writes it by the names of its cases
  val sdl = schema
    .binds(Binding.scalar["Stamp", Stamp], Binding.enumeration["Mood", Mood])
    .definition("""
    scalar Stamp
    enum Mood { HAPPY SAD }
    type Entry { at: Stamp! edits: [Stamp!]! seen: Stamp mood: Mood! moods: [Mood] }
    extend type Query { entries: [Entry!]! latest: Stamp mood: Mood! }
    """)

  final case class Entry(at: Stamp, edits: List[Stamp], seen: Option[Stamp], mood: Mood, moods: List[Option[Mood]])

  // a result with a String where the SDL type is bound to Stamp
  final case class WrongEntry(
      at: String,
      edits: List[Stamp],
      seen: Option[Stamp],
      mood: Mood,
      moods: List[Option[Mood]]
  )

  val entry = Entry(Stamp(1), List(Stamp(2), Stamp(3)), None, Mood.SAD, List(Some(Mood.HAPPY), None))

  def source[E](entries: List[E]) =
    Source[IO]("entries", sdl)(
      resolver.root[IO](sdl.Query.entries)(_ => IO.pure(entries)),
      resolver.root[IO](sdl.Query.latest)(_ => IO.pure(Option(Stamp(9)))),
      resolver.root[IO](sdl.Query.mood)(_ => IO.pure(Mood.HAPPY))
    )
}

/** Result fields of built-in scalars and of an enum with no binding. */
object ResultFixture {

  final case class PetId(value: Long)
  final case class OwnerId(value: String)

  // the encoder of each result binding is taken here, where the binding is written
  val bindings = {
    given Encoder[PetId]   = Encoder[String].contramap(id => s"pet-${id.value}")
    given Encoder[OwnerId] = Encoder[String].contramap(_.value)
    Bindings(ServerBinding.result["ID", PetId], ServerBinding.result["ID", OwnerId], ServerBinding.result["Int", Long])
  }

  val sdl = schema
    .binds(bindings)
    .definition("""
    enum Size { SMALL LARGE }
    type Pet { id: ID! owner: ID friends: [ID!]! name: String! age: Int! weight: Float! size: Size! legs: Int! }
    extend type Query { pets(id: ID): [Pet!]! }
    """)

  final case class Pet(
      id: PetId,
      owner: Option[OwnerId],
      friends: List[PetId],
      name: String,
      age: Long,
      weight: Double,
      size: sdl.Size,
      legs: Int
  )

  val rex = Pet(
    id = PetId(1),
    owner = Some(OwnerId("o1")),
    friends = List(PetId(2), PetId(3)),
    name = "Rex",
    age = 4L,
    weight = 9.5,
    size = "LARGE",
    legs = 4
  )

  def source[P](pets: List[P]) = Source[IO]("pets", sdl)(resolver.root[IO](sdl.Query.pets)(_ => IO.pure(pets)))

  // the same fragment with no result binding
  val plain = schema.definition("""
    enum Size { SMALL LARGE }
    type Pet { id: ID! age: Int! size: Size! }
    extend type Query { pets: [Pet!]! }
    """)

  final case class DomainId(id: PetId, age: Int, size: plain.Size)
  final case class LongAge(id: String, age: Long, size: plain.Size)
  final case class TextSize(id: String, age: Int, size: String)

  def plainSource[P] = Source[IO]("pets", plain)(resolver.root[IO](plain.Query.pets)(_ => IO.pure(List.empty[P])))
}

/** Two sources that each read `Stamp` in an argument. They must agree on its binding. */
object AgreementFixture {
  import BoundOutputFixture.Stamp

  val stamp        = Binding.scalar["Stamp", Stamp]
  val anotherStamp = Binding.scalar["Stamp", Stamp]
  val textStamp    = Binding.scalar["Stamp", String]

  val declares = schema
    .binds(stamp)
    .definition("""
    scalar Stamp
    extend type Query { after(stamp: Stamp): Boolean! }
    """)

  val same      = schema.binds(stamp).definition("""extend type Query { before(stamp: Stamp): Boolean! }""")
  val another   = schema.binds(anotherStamp).definition("""extend type Query { before(stamp: Stamp): Boolean! }""")
  val different = schema.binds(textStamp).definition("""extend type Query { before(stamp: Stamp): Boolean! }""")

  val inline = schema
    .binds(Binding.scalar["Stamp", Stamp])
    .definition("""extend type Query { before(stamp: Stamp): Boolean! }""")

  val group       = Bindings(stamp)
  val groupOne    = schema
    .binds(group)
    .definition("""
    scalar Stamp
    extend type Query { after(stamp: Stamp): Boolean! }
    """)
  val groupTwo    = schema.binds(group).definition("""extend type Query { before(stamp: Stamp): Boolean! }""")
  val groupFirst  = Source[IO]("first", groupOne)(resolver.root[IO](groupOne.Query.after)(_ => IO.pure(true)))
  val groupSecond = Source[IO]("second", groupTwo)(resolver.root[IO](groupTwo.Query.before)(_ => IO.pure(true)))

  val first = Source[IO]("first", declares)(resolver.root[IO](declares.Query.after)(_ => IO.pure(true)))

  val sameSource      = Source[IO]("second", same)(resolver.root[IO](same.Query.before)(_ => IO.pure(true)))
  val anotherSource   = Source[IO]("second", another)(resolver.root[IO](another.Query.before)(_ => IO.pure(true)))
  val differentSource = Source[IO]("second", different)(resolver.root[IO](different.Query.before)(_ => IO.pure(true)))
  val inlineSource    = Source[IO]("second", inline)(resolver.root[IO](inline.Query.before)(_ => IO.pure(true)))
}

/** A type with a binding is the bound Scala type in a result, and the binding writes it. */
final class BoundOutputSuite extends munit.CatsEffectSuite {
  import BoundOutputFixture.*

  test("the binding writes a bound type in each position: a field, a list, an Option, and a root field") {
    // a second encoder for Stamp, in scope where the sources are composed. The composition does not look for one.
    given Encoder[Stamp] = Encoder[String].contramap(stamp => s"wrong ${stamp.seconds}")

    Run(Torpor[IO](source(List(entry))), "{ entries { at edits seen mood moods } latest mood }").map { response =>
      assertEquals(
        response.data,
        parse(
          """{"entries":[{"at":1,"edits":[2,3],"seen":null,"mood":"SAD","moods":["HAPPY",null]}],"latest":9,"mood":"HAPPY"}"""
        ).fold(e => fail(e.message), identity)
      )
    }
  }

  test("a result that is not the bound Scala type does not compile") {
    val errors = typeCheckErrors(
      "Torpor[IO](BoundOutputFixture.source(List.empty[BoundOutputFixture.WrongEntry]))"
    ).map(_.message)
    assert(errors.exists(_.contains("the SDL type Stamp is bound to Stamp, but the Scala type is String")), errors)
  }

  // ---- a result field of a built-in scalar, and of an enum with no binding ----

  test("a result binding writes a domain type for a built-in scalar, and no Encoder in scope changes a leaf") {
    import ResultFixture.*
    // encoders in scope where the sources are composed. The composition does not look for one.
    given Encoder[PetId]  = Encoder[String].contramap(_ => "wrong")
    given Encoder[String] = Encoder.encodeString.contramap(_ => "wrong")
    given Encoder[Int]    = Encoder.encodeInt.contramap(_ => -1)

    Run(Torpor[IO](source(List(rex))), "{ pets { id owner friends name age weight size legs } }").map { response =>
      assertEquals(
        response.data,
        parse(
          """{"pets":[{"id":"pet-1","owner":"o1","friends":["pet-2","pet-3"],"name":"Rex","age":4,"weight":9.5,"size":"LARGE","legs":4}]}"""
        ).fold(e => fail(e.message), identity)
      )
    }
  }

  test("a result binding does not change the type of an argument") {
    assertEquals(
      typeCheckErrors("val f = ResultFixture.sdl.Query.pets; def g(args: f.Args): Option[String] = args.id"),
      Nil
    )
  }

  private inline def refused(inline code: String): List[String] = typeCheckErrors(code).map(_.message)

  test("a domain type for ID with no result binding does not compile") {
    val errors = refused("Torpor[IO](ResultFixture.plainSource[ResultFixture.DomainId])")
    assert(errors.exists(_.contains("""give ServerBinding.result["ID", PetId]""")), errors)
  }

  test("a Long for an Int field does not compile, because an Int is 32 bits") {
    val errors = refused("Torpor[IO](ResultFixture.plainSource[ResultFixture.LongAge])")
    assert(
      errors.exists(_.contains("the SDL type Int is the Scala type Int, but the Scala type is Long")),
      errors
    )
  }

  test("a String for an enum field does not compile: the field is one of the values of the enum") {
    val errors = refused("Torpor[IO](ResultFixture.plainSource[ResultFixture.TextSize])")
    assert(
      errors.exists(_.contains("""the SDL enum Size is one of its values as a string literal ("SMALL" | "LARGE")""")),
      errors
    )
  }

  test("a result binding can be given to binds one by one, next to other bindings") {
    val errors = refused(
      """schema
           .binds(Binding.scalar["Stamp", Long])
           .binds(Binding.enumeration["Mood", BoundOutputFixture.Mood], ServerBinding.result["String", BoundOutputFixture.Stamp])
           .definition("scalar Stamp enum Mood { HAPPY SAD } extend type Query { x: String }")"""
    )
    assertEquals(errors, Nil)
  }

  test("a result binding is for a built-in scalar only") {
    val errors = refused(
      """schema.binds(ServerBinding.result["Stamp", String]).definition("extend type Query { x: Int }")"""
    )
    assert(errors.exists(_.contains("ServerBinding.result is for a built-in scalar")), errors)
  }

  // ---- the sources of one server agree on each binding ----

  test("two sources with the same binding value compose") {
    Run(Torpor[IO]((AgreementFixture.first, AgreementFixture.sameSource)), "{ after(stamp: 1) before(stamp: 2) }")
      .map(response => assertEquals(response.errors.toList, Nil))
  }

  test("two sources that bind one SDL type to different Scala types do not compile") {
    val errors =
      typeCheckErrors("Torpor[IO]((AgreementFixture.first, AgreementFixture.differentSource))").map(_.message)
    assert(
      errors.exists(
        _.contains(
          "the SDL type Stamp has more than one binding: source 'first' binds it to Stamp, and source 'second' binds it to String"
        )
      ),
      errors
    )
  }

  test("two sources with two binding values for one SDL type do not compile") {
    // the Scala types agree. The codecs can differ, and the compiler cannot compare them, so it asks for one value.
    val errors = typeCheckErrors("Torpor[IO]((AgreementFixture.first, AgreementFixture.anotherSource))").map(_.message)
    assert(
      errors.exists(
        _.contains("the sources 'first' and 'second' do not take the same binding value for the SDL type Stamp")
      ),
      errors
    )
  }

  test("two sources that each make the binding where they take it do not compile") {
    val errors = typeCheckErrors("Torpor[IO]((AgreementFixture.first, AgreementFixture.inlineSource))").map(_.message)
    assert(errors.exists(_.contains("do not take the same binding value for the SDL type Stamp")), errors)
  }

  test("two sources that take one Bindings value compose") {
    Run(Torpor[IO]((AgreementFixture.groupFirst, AgreementFixture.groupSecond)), "{ after(stamp: 1) before(stamp: 2) }")
      .map(response => assertEquals(response.errors.toList, Nil))
  }
}
