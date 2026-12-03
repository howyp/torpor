package net.andimiller.torpor.source

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.Json
import io.circe.parser.parse
import net.andimiller.torpor.core.ObjectType
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

object UnionsFixture {

  // the name of each class is the name of its member, so the sealed trait binds them all
  sealed trait Expression
  final case class Leaf(value: String)           extends Expression
  final case class And(values: List[Expression]) extends Expression
  final case class Plain(id: String)

  val expressionObjects = (ObjectType.sealedTrait["Expression", Expression], ObjectType["Plain", Plain])

  val expression: Expression = And(List(Leaf("a"), Leaf("b")))

  val sdl = schema.definition("""
    type Leaf { value: String! }
    type And { values: [Expression!]! }
    union Expression = Leaf | And
    type Plain { id: ID! }
    extend type Query { expression: Expression, plain: Plain }
    """)

  val expressions: Torpor[IO] = Torpor[IO](
    Source[IO]("expressions", sdl)(
      (
        resolver.root[IO](sdl.Query.expression)(_ => IO.pure(Option(expression))),
        resolver.root[IO](sdl.Query.plain)(_ => IO.pure(Option(Plain("p1"))))
      )
    ),
    expressionObjects
  )

  val extendedSdl = schema.definition("""
    type Leaf { value: String! }
    type And { values: [Expression!]! }
    union Expression = Leaf | And
    extend type And { count: Int! }
    extend type Query { expression: Expression }
    """)

  val extended: Torpor[IO] = Torpor[IO](
    Source[IO]("expressions", extendedSdl)(
      (
        resolver.root[IO](extendedSdl.Query.expression)(_ => IO.pure(Option(expression))),
        resolver
          .field[IO](extendedSdl.And.count)
          .key((and: And) => and.values.size)
          .batch((_, keys: NonEmptyList[Int]) => IO.pure(keys.toList.map(size => size -> size).toMap))
      )
    ),
    expressionObjects
  )

  sealed trait Entry
  final case class File(name: String, size: Int) extends Entry
  final case class Folder(name: String)          extends Entry

  val entryObjects = ObjectType.sealedTrait["Entry", Entry]

  // `size` is a resolver on Folder and a value on File. The definition of the interface cannot say that.
  val filesSdl = schema.definition("""
    interface Entry { name: String! size: Int! }
    type File implements Entry { name: String! size: Int! }
    type Folder implements Entry { name: String! }
    extend type Folder { size: Int! }
    extend type Query { entries: [Entry!]! }
    """)

  val files: Torpor[IO] = Torpor[IO](
    Source[IO]("files", filesSdl)(
      (
        resolver.root[IO](filesSdl.Query.entries)(_ => IO.pure(List[Entry](File("a", 1), Folder("b")))),
        resolver
          .field[IO](filesSdl.Folder.size)
          .key((folder: Folder) => folder.name)
          .batch((_, keys: NonEmptyList[String]) => IO.pure(keys.toList.map(_ -> 7).toMap))
      )
    ),
    entryObjects
  )

  sealed trait Animal
  final case class Cat(name: String)                  extends Animal
  final case class Dog(name: String)                  extends Animal
  final case class Fish(name: String, keeper: String) extends Animal

  val animalObjects = ObjectType.sealedTrait["Animal", Animal]

  // `keeper` is added to the interface and to Cat and Dog, so one resolver serves them. Fish holds it as a value.
  val animalsSdl = schema.definition("""
    interface Animal { name: String! }
    extend interface Animal { keeper(prefix: String): String! }
    type Cat implements Animal { name: String! }
    type Dog implements Animal { name: String! }
    type Fish implements Animal { name: String! keeper(prefix: String): String! }
    extend type Cat { keeper(prefix: String): String! }
    extend type Dog { keeper(prefix: String): String! }
    extend type Query { animals: [Animal!]! cat: Cat! }
    """)

  /** The keys of each call to the interface's resolver. */
  final class Calls {
    private val seen               = new java.util.concurrent.ConcurrentLinkedQueue[List[String]]()
    def record(keys: List[String]) = IO(seen.add(keys)).void
    def all: List[List[String]]    = seen.toArray.toList.map(_.asInstanceOf[List[String]])
  }

  def animals(calls: Calls): Torpor[IO] = Torpor[IO](
    Source[IO]("animals", animalsSdl)(
      (
        resolver.root[IO](animalsSdl.Query.animals)(_ =>
          IO.pure(List[Animal](Cat("tom"), Dog("rex"), Fish("nemo", "marlin")))
        ),
        resolver.root[IO](animalsSdl.Query.cat)(_ => IO.pure(Cat("felix"))),
        resolver
          .field[IO](animalsSdl.Animal.keeper)
          .key {
            case Cat(name)     => name
            case Dog(name)     => name
            case Fish(name, _) => name
          }
          .batch { (args, keys: NonEmptyList[String]) =>
            calls
              .record(keys.toList)
              .as(keys.toList.map(key => key -> s"${args.prefix.getOrElse("")}keeper of $key").toMap)
          }
      )
    ),
    animalObjects
  )

  // what every item has, in one value that each class exports: the fields of `Item` are members, not case fields. A
  // case class is a `Product`, so the export names its fields rather than taking all of its members.
  final case class Common(id: String, title: String)
  sealed trait Item {
    val common: Common
    export common.{id, title}
  }
  final case class Book(common: Common, pages: Int) extends Item
  final case class Film(common: Common)             extends Item {
    def minutes: Int = 90
  }

  val itemObjects = ObjectType.sealedTrait["Item", Item]

  val itemsSdl = schema.definition("""
    interface Item { id: ID! title: String! }
    type Book implements Item { id: ID! title: String! pages: Int! }
    type Film implements Item { id: ID! title: String! minutes: Int! }
    extend type Query { items: [Item!]! }
    """)

  val items: Torpor[IO] = Torpor[IO](
    Source[IO]("items", itemsSdl)(
      resolver.root[IO](itemsSdl.Query.items)(_ =>
        IO.pure(List[Item](Book(Common("b1", "Dune"), 412), Film(Common("f1", "Alien"))))
      )
    ),
    itemObjects
  )

  /** Each class has the name of the other member. Only its ObjectType says which member a value is. */
  object Swapped {
    sealed trait Pet
    final case class Cat(name: String, barks: Boolean) extends Pet
    final case class Dog(name: String, lives: Int)     extends Pet

    // each ObjectType names the other member
    val objects = (ObjectType["Dog", Cat], ObjectType["Cat", Dog])

    val sdl = schema.definition("""
      interface Pet { name: String! }
      type Dog implements Pet { name: String! barks: Boolean! }
      type Cat implements Pet { name: String! lives: Int! }
      union Favourite = Dog | Cat
      extend type Query { pets: [Pet!]! favourite: Favourite dog: Dog! }
      """)

    val pets: Torpor[IO] = Torpor[IO](
      Source[IO]("pets", sdl)(
        (
          resolver.root[IO](sdl.Query.pets)(_ => IO.pure(List[Pet](Cat("rex", barks = true), Dog("tom", lives = 9)))),
          resolver.root[IO](sdl.Query.favourite)(_ => IO.pure(Option[Pet](Dog("tom", lives = 9)))),
          resolver.root[IO](sdl.Query.dog)(_ => IO.pure(Cat("rex", barks = true)))
        )
      ),
      objects
    )
  }
}

/** Unions and interfaces: a fragment on a member, `__typename` at each level, and a union inside a union. */
final class UnionsSuite extends munit.CatsEffectSuite {
  import UnionsFixture.*

  test("a fragment selects by the class of the value, two levels deep") {
    val query = """{
      expression {
        __typename
        ... on And { values { __typename ... on Leaf { value } } }
        ... on Leaf { value }
      }
      plain { __typename id }
    }"""

    Run(expressions, query).map { response =>
      val data = response.data.hcursor
      assertEquals(data.downField("expression").get[String]("__typename").toOption, Some("And"))
      assertEquals(data.downField("expression").downField("values").downN(1).get[String]("value").toOption, Some("b"))
      assertEquals(
        data.downField("expression").downField("values").downN(0).get[String]("__typename").toOption,
        Some("Leaf")
      )
      assert(data.downField("expression").downField("value").focus.isEmpty, "the Leaf fragment adds nothing to an And")
      assertEquals(data.downField("plain").get[String]("__typename").toOption, Some("Plain"))
      assertEquals(data.downField("plain").get[String]("id").toOption, Some("p1"))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("a field that a source adds to one member is a node that gets that member as its parent") {
    Run(extended, "{ expression { ... on And { count } } }").map { response =>
      assertEquals(response.data.hcursor.downField("expression").get[Int]("count").toOption, Some(2))
      assertEquals(response.errors.toList, Nil)
    }
  }

  test("a field that an interface adds is one batch for every implementer that its resolver serves") {
    val calls = new Calls
    Run(animals(calls), "{ animals { name keeper } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      val keepers = response.data.hcursor.downField("animals").values.map(_.toList).getOrElse(Nil)
      assertEquals(
        keepers.flatMap(_.hcursor.get[String]("keeper").toOption),
        List("keeper of tom", "keeper of rex", "marlin")
      )
      assertEquals(calls.all.map(_.sorted), List(List("rex", "tom")))
    }
  }

  test("the interface's resolver serves the field on an implementer, with its arguments") {
    val calls = new Calls
    Run(animals(calls), """{ cat { keeper(prefix: "the ") } animals { ... on Dog { keeper } } }""").map { response =>
      assertEquals(response.errors.toList, Nil)
      assertEquals(response.data.hcursor.downField("cat").get[String]("keeper").toOption, Some("the keeper of felix"))
      assertEquals(
        response.data.hcursor.downField("animals").downN(1).get[String]("keeper").toOption,
        Some("keeper of rex")
      )
    }
  }

  test("a fragment on one implementer adds to that implementer only") {
    val calls = new Calls
    Run(animals(calls), "{ animals { keeper ... on Cat { again: keeper } } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      val animals = response.data.hcursor.downField("animals").values.map(_.toList).getOrElse(Nil)
      assertEquals(
        animals.map(_.hcursor.get[String]("keeper").toOption),
        List(Some("keeper of tom"), Some("keeper of rex"), Some("marlin"))
      )
      assertEquals(animals.map(_.hcursor.get[String]("again").toOption), List(Some("keeper of tom"), None, None))
    }
  }

  test("a field is read from an exported member or a def, not only from a case field") {
    Run(items, "{ items { id title ... on Book { pages } ... on Film { minutes } } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      val items = response.data.hcursor.downField("items").values.map(_.toList).getOrElse(Nil)
      assertEquals(items.flatMap(_.hcursor.get[String]("title").toOption), List("Dune", "Alien"))
      assertEquals(items.flatMap(_.hcursor.get[Int]("pages").toOption), List(412))
      assertEquals(items.flatMap(_.hcursor.get[Int]("minutes").toOption), List(90))
    }
  }

  test("a field selected on an interface comes from the resolver or the value of each implementer") {
    Run(files, "{ entries { __typename name size } }").map { response =>
      assertEquals(response.errors.toList, Nil)
      val entries = response.data.hcursor.downField("entries").values.map(_.toList).getOrElse(Nil)
      assertEquals(entries.flatMap(_.hcursor.get[String]("__typename").toOption), List("File", "Folder"))
      assertEquals(entries.flatMap(_.hcursor.get[Int]("size").toOption), List(1, 7))
    }
  }

  private def json(text: String): Json = parse(text).fold(e => fail(e.message), identity)

  test("only the ObjectType says which member a value is, not the name of its class") {
    val query = """{
      pets { __typename name ... on Dog { barks } ... on Cat { lives } }
      favourite { __typename ... on Dog { barks } ... on Cat { lives } }
      dog { __typename barks }
    }"""
    Run(Swapped.pets, query).map { response =>
      assertEquals(
        response.toJson,
        json("""{"data":{
          "pets":[{"__typename":"Dog","name":"rex","barks":true},{"__typename":"Cat","name":"tom","lives":9}],
          "favourite":{"__typename":"Cat","lives":9},
          "dog":{"__typename":"Dog","barks":true}}}""")
      )
    }
  }
}
