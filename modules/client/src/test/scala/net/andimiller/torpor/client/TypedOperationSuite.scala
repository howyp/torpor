package net.andimiller.torpor.client

import io.circe.{Decoder, Json}
import net.andimiller.torpor.core.{Binding, Bindings, ServerBinding}

import java.time.LocalDate

/** Value classes, written as the value they wrap. */
final case class Count(value: Int) extends AnyVal

final case class Label(value: String) extends AnyVal

object Label {
  given Decoder[Label] = Decoder.decodeString.map(Label(_))
}

/** The Scala enum of the SDL enum `Genre`. */
enum Genre { case FICTION, SCIENCE }

/** A filter of shelves, as a case class: an input object by the names of its fields. */
final case class Filter(genre: Genre, minItems: Option[Int])

/** What compiles and what does not when an operation's types are written by the macro. */
final class TypedOperationSuite extends munit.FunSuite {

  private val library = Api
    .binds(Binding.scalar["Date", LocalDate], Binding.enumeration["Genre", Genre])
    .definition(LibrarySchema.sdl)
  private val petshop = Api.definition(PetshopSchema.sdl)

  private val shelves = library.operation(
    """
      query Shelves($filter: ShelfFilter, $first: Int = 10, $names: [String!]!) {
        shelves(filter: $filter, first: $first, names: $names) {
          name
          published
        }
      }
    """
  )

  test("an Api takes the schema as a literal") {
    val literal = Api.definition("type Query { answer: Int! }").operation("{ answer }")

    val read: literal.Data => Int = _.answer
  }

  test("a schema that does not parse does not compile") {
    val errors = compileErrors("""Api.definition("type Query { pets: }")""")

    assert(errors.contains("cannot parse SDL"), errors)
  }

  test("an operation keeps its document") {
    assert(shelves.document.contains("query Shelves"), shelves.document)
  }

  test("an operation keeps its name") {
    assertEquals(shelves.name, Some("Shelves"))
  }

  test("a variable is given by name") {
    val pet = petshop.operation("query P($id: ID!) { pet(id: $id) { name } }")

    assertEquals(pet(id = "1").variables.toMap, Map("id" -> Json.fromString("1")))
  }

  test("a variable with a default may be left out") {
    val pets = petshop.operation("query P($first: Int! = 2) { pets(first: $first) { name } }")

    assertEquals(pets().variables.toMap, Map.empty)
  }

  test("a nullable variable may be left out") {
    val pets = petshop.operation("query P($first: Int) { pets(first: $first) { name } }")

    assertEquals(pets().variables.toMap, Map.empty)
  }

  test("a variable given as None is left out") {
    val pets = petshop.operation("query P($first: Int) { pets(first: $first) { name } }")

    assertEquals(pets(first = None).variables.toMap, Map.empty)
  }

  test("a list variable given as Nil is sent as an empty list") {
    assertEquals(shelves(names = Nil).variables.toMap, Map("names" -> Json.arr()))
  }

  test("a union has a view per member") {
    val home = petshop.operation("{ home(pet: \"1\") { ... on Owner { name } ... on Shelter { capacity } } }")

    val read: home.Data => Option[Int] = _.home.flatMap(_.asShelter).map(_.capacity)
  }

  test("a union has __typename, the names of its members") {
    val home = petshop.operation("{ home(pet: \"1\") { ... on Owner { name } } }")

    val read: home.Data => Option["Owner" | "Shelter"] = _.home.map(_.__typename)
  }

  test("the document that is sent selects __typename in a union") {
    val home = petshop.operation("{ home(pet: \"1\") { ... on Owner { name } } }")

    assert(home.document.contains("__typename"), home.document)
  }

  test("an enum variable takes a literal of its values") {
    val pets = petshop.operation("query P($species: Species) { pets(species: $species) { name } }")

    assertEquals(pets(species = "DOG").variables.toMap.get("species"), Some(Json.fromString("DOG")))
  }

  test("an enum variable given a literal that is not one of its values does not compile") {
    val pets   = petshop.operation("query P($species: Species) { pets(species: $species) { name } }")
    val errors = compileErrors("""pets(species = "BIRD")""")

    assert(
      errors.contains("$species is the enum Species in the schema, but \"BIRD\" is not one of its values: DOG, CAT"),
      errors
    )
  }

  test("a value class is written as the value it wraps") {
    val pets = petshop.operation("query P($first: Int) { pets(first: $first) { name } }")

    assertEquals(pets(first = Count(2)).variables.toMap.get("first"), Some(Json.fromInt(2)))
  }

  test("a value class that wraps a value of the wrong type for a variable does not compile") {
    val pets   = petshop.operation("query P($first: Int) { pets(first: $first) { name } }")
    val errors = compileErrors("""pets(first = Label("two"))""")

    assert(
      errors.contains("$first is the scalar Int in the schema, so it is written as BigInt or Int or Long, not String"),
      errors
    )
  }

  test("a variable given as null is sent as null") {
    val request = shelves(names = List("fiction"), first = null)

    assertEquals(request.variables.toMap.get("first"), Some(Json.Null))
  }

  test("an input object's field given as null is sent as null") {
    val request = shelves(names = List("fiction"), filter = input(genre = Genre.FICTION, minItems = null))

    assertEquals(
      request.variables.toMap.get("filter"),
      Some(Json.obj("genre" -> Json.fromString("FICTION"), "minItems" -> Json.Null))
    )
  }

  test("null for a variable that must be given a value does not compile") {
    val errors = compileErrors("""shelves(names = null)""")

    assert(errors.contains("$names must be given a value, so it cannot be null"), errors)
  }

  test("an input object is written with input(…)") {
    val request = shelves(names = List("fiction"), filter = input(genre = Genre.FICTION))

    assertEquals(request.variables.toMap.get("filter"), Some(Json.obj("genre" -> Json.fromString("FICTION"))))
  }

  test("an input object's field given as None is left out") {
    val request = shelves(names = List("fiction"), filter = input(genre = Genre.FICTION, minItems = Option.empty[Int]))

    assertEquals(request.variables.toMap.get("filter"), Some(Json.obj("genre" -> Json.fromString("FICTION"))))
  }

  test("an input object may hold a list of input objects") {
    val request = shelves(
      names = List("fiction"),
      filter = input(
        genre = Genre.FICTION,
        or = List(input(genre = Genre.SCIENCE, minItems = None), input(genre = Genre.FICTION, minItems = Some(3)))
      )
    )

    assertEquals(
      request.variables.toMap.get("filter").map(_.noSpaces),
      Some("""{"genre":"FICTION","or":[{"genre":"SCIENCE"},{"genre":"FICTION","minItems":3}]}""")
    )
  }

  test("the input objects of one list may have different fields") {
    val request = shelves(
      names = Nil,
      filter = input(
        genre = Genre.FICTION,
        or = List(input(genre = Genre.SCIENCE), input(genre = Genre.FICTION, minItems = 3))
      )
    )

    assertEquals(
      request.variables.toMap.get("filter").map(_.noSpaces),
      Some("""{"genre":"FICTION","or":[{"genre":"SCIENCE"},{"genre":"FICTION","minItems":3}]}""")
    )
  }

  test("a field that cannot be null is read as its type") {
    val read: shelves.Data => List[String] = _.shelves.map(_.name)
  }

  test("a nullable field is read as an Option") {
    val pets = petshop.operation("{ pets { age } }")

    val read: pets.Data => List[Option[Int]] = _.pets.map(_.age)
  }

  test("a list is read as a List") {
    val tags = library.operation("{ shelves(names: []) { tags } }")

    val read: tags.Data => List[List[String]] = _.shelves.map(_.tags)
  }

  test("an object is read as a record of the fields that the operation selects") {
    val pets = petshop.operation("{ pets { owner { name } } }")

    val read: pets.Data => List[Option[String]] = _.pets.map(_.owner.map(_.name))
  }

  test("an alias is the name that the field is read by") {
    val fiction = library.operation("{ fiction: shelves(names: [\"fiction\"]) { name } }")

    val read: fiction.Data => List[String] = _.fiction.map(_.name)
  }

  test("a custom scalar is read as the type of its binding") {
    val read: shelves.Data => List[Option[LocalDate]] = _.shelves.map(_.published)
  }

  test("a custom scalar with no binding does not compile") {
    val errors =
      compileErrors("""Api.definition(LibrarySchema.sdl).operation("{ shelves(names: []) { published } }")""")

    assert(errors.contains("Shelf.published is the scalar Date, which has no binding"), errors)
  }

  test("an enum with a binding is read as its Scala enum") {
    val genres = Api
      .binds(Binding.scalar["Date", LocalDate], Binding.enumeration["Genre", Genre])
      .definition("""enum Genre { FICTION SCIENCE } scalar Date type Query { genres: [Genre!]! }""")
      .operation("{ genres }")

    val read: genres.Data => List[Genre] = _.genres
  }

  test("an enum variable with a binding is written by its binding") {
    val request = shelves(names = Nil, filter = input(genre = Genre.SCIENCE))

    assertEquals(request.variables.toMap.get("filter"), Some(Json.obj("genre" -> Json.fromString("SCIENCE"))))
  }

  test("an enum variable with a binding does not take a literal") {
    val errors = compileErrors("""shelves(names = Nil, filter = input(genre = "SCIENCE"))""")

    assert(
      errors.contains(
        "$filter.genre is the enum Genre, which the API binds to Genre, so it is written as a Genre, not \"SCIENCE\""
      ),
      errors
    )
  }

  test("an input object may be a case class") {
    val request = shelves(names = Nil, filter = Filter(genre = Genre.FICTION, minItems = Some(2)))

    assertEquals(
      request.variables.toMap.get("filter"),
      Some(Json.obj("genre" -> Json.fromString("FICTION"), "minItems" -> Json.fromInt(2)))
    )
  }

  test("a variable of a bound scalar is written by its binding") {
    val pet = Api
      .binds(Binding.scalar["ID", Long])
      .definition(PetshopSchema.sdl)
      .operation(
        "query P($id: ID!) { pet(id: $id) { name } }"
      )

    assertEquals(pet(id = 7L).variables.toMap, Map("id" -> Json.fromLong(7)))
  }

  test("a variable of a bound scalar given another type does not compile") {
    val pet    = Api
      .binds(Binding.scalar["ID", Long])
      .definition(PetshopSchema.sdl)
      .operation(
        "query P($id: ID!) { pet(id: $id) { name } }"
      )
    val errors = compileErrors("""pet(id = "7")""")

    assert(errors.contains("$id is the scalar ID, which the API binds to Long, so it is written as a Long"), errors)
  }

  test("reading a field the operation does not select does not compile") {
    val errors = compileErrors("""(data: shelves.Data) => data.shelves.map(_.tags)""")

    assert(errors.contains("tags"), errors)
  }

  test("leaving out a variable that must be given a value does not compile") {
    val errors = compileErrors("""shelves(first = 2)""")

    assert(errors.contains("$names must be given a value"), errors)
  }

  test("a variable the operation does not declare does not compile") {
    val errors = compileErrors("""shelves(names = List("a"), limit = 2)""")

    assert(errors.contains("the operation declares no variable '$limit'"), errors)
  }

  test("a single value for a list variable does not compile") {
    val errors = compileErrors("""shelves(names = "fiction")""")

    assert(errors.contains("$names is a list in the schema, so it is written as a collection, not"), errors)
  }

  test("a value of the wrong type for a variable does not compile") {
    val errors = compileErrors("""shelves(names = List("a"), first = "two")""")

    assert(
      errors.contains("$first is the scalar Int in the schema, so it is written as BigInt or Int or Long, not String"),
      errors
    )
  }

  test("an input object with a field its type does not have does not compile") {
    val errors = compileErrors("""shelves(names = List("a"), filter = input(genre = "FICTION", colour = "red"))""")

    assert(errors.contains("$filter has a field 'colour', which the input type ShelfFilter does not have"), errors)
  }

  test("an input object without a field its type requires does not compile") {
    val errors = compileErrors("""shelves(names = List("a"), filter = input(minItems = 3))""")

    assert(errors.contains("$filter.genre must be given a value"), errors)
  }

  test("a plain value where an input object is wanted does not compile") {
    val errors = compileErrors("""shelves(names = List("a"), filter = "FICTION")""")

    assert(
      errors.contains("$filter is the input type ShelfFilter in the schema, so it is written with input(…)"),
      errors
    )
  }

  test("a literal argument of the wrong type does not compile") {
    val errors = compileErrors("""petshop.operation("{ pets(first: \"two\") { name } }")""")

    assert(errors.contains("Expected type 'Int', found '\"two\"'"), errors)
  }

  test("a variable used where another type is expected does not compile") {
    val errors = compileErrors("""petshop.operation("query Q($first: String) { pets(first: $first) { name } }")""")

    assert(
      errors.contains("Variable '$first' of type 'String' used in position expecting type 'Int'"),
      errors
    )
  }

  test("a fragment that can never apply does not compile") {
    val errors = compileErrors("""petshop.operation("{ pets { ... on Shelter { name } } }")""")

    assert(errors.contains("objects of type 'Pet' can never be of type 'Shelter'"), errors)
  }

  test("an operation may interpolate a constant selection that several operations share") {
    inline val petFields = "id name age owner { name }"

    val pets = petshop.operation(
      s"""
        query All {
          pets { $petFields }
        }
      """
    )

    val read: pets.Data => List[Option[Option[String]]] = _.pets.map(pet => pet.age.map(_ => pet.owner.map(_.name)))
  }

  test("an operation may be joined from constant strings with +") {
    val pet = petshop.operation("query P($id: ID!) { pet(id: $id) { " + "name" + " } }")

    assertEquals(pet.name, Some("P"))
  }

  test("an operation may be trimmed with stripMargin") {
    val pets = petshop.operation("""{
                                   |  pets { id name age owner { name } }
                                   |}""".stripMargin)

    assert(pets.document.startsWith("{\n  pets"), pets.document)
  }

  test("an operation built from a value the compiler cannot read does not compile") {
    val errors = compileErrors(
      """val fields = List("id").mkString
         petshop.operation(s"{ pets { $fields } }")"""
    )

    assert(errors.contains("the operation must be a constant string"), errors)
  }

  test("a document that is not valid against the schema does not compile") {
    val errors = compileErrors("""library.operation("{ shelves(names: []) { nickname } }")""")

    assert(errors.contains("nickname"), errors)
  }

  test("a field binding reads one field as its type") {
    val pets =
      Api.binds(ClientBinding.field["Pet.id", Label]).definition(PetshopSchema.sdl).operation("{ pets { id } }")

    val read: pets.Data => List[Label] = _.pets.map(_.id)
  }

  test("a field binding wins over the binding of the type of the field") {
    val pets = Api
      .binds(Binding.scalar["ID", Long], ClientBinding.field["Pet.id", Label])
      .definition(PetshopSchema.sdl)
      .operation("{ pets { id } }")

    val read: pets.Data => List[Label] = _.pets.map(_.id)
  }

  test("a field binding of a field that the schema does not have does not compile") {
    val errors = compileErrors("""Api.binds(ClientBinding.field["Pet.colour", Label]).definition(PetshopSchema.sdl)""")

    assert(errors.contains("ClientBinding.field[\"Pet.colour\", …]: the schema has no field Pet.colour"), errors)
  }

  test("a field binding of a field that is an object does not compile") {
    val errors = compileErrors("""Api.binds(ClientBinding.field["Pet.owner", Label]).definition(PetshopSchema.sdl)""")

    assert(errors.contains("a field binding is for a field of a scalar or an enum"), errors)
  }

  test("a binding of a type that is not a scalar or an enum does not compile") {
    val errors = compileErrors("""Api.binds(Binding.scalar["Shelf", String]).definition(LibrarySchema.sdl)""")

    assert(errors.contains("Shelf is a object, and Binding.scalar is for a scalar or an enum"), errors)
  }

  test("an enum binding whose cases are not the values of the SDL enum does not compile") {
    val errors = compileErrors("""Api.binds(Binding.enumeration["Species", Genre]).definition(PetshopSchema.sdl)""")

    assert(errors.contains("the cases of Genre are not the values of the SDL enum Species"), errors)
  }

  test("two bindings of one type do not compile") {
    val errors =
      compileErrors(
        """Api.binds(Binding.scalar["ID", Long], Binding.scalar["ID", String]).definition(PetshopSchema.sdl)"""
      )

    assert(errors.contains("ID has 2 bindings; give one"), errors)
  }

  test("a binding of a type that the schema does not have is for another API, and compiles") {
    val api = Api.binds(Binding.scalar["Date", LocalDate]).definition(PetshopSchema.sdl)
  }

  test("a Bindings value with a server binding in it does not compile") {
    val errors = compileErrors(
      """val server = Bindings(Binding.scalar["Date", LocalDate], ServerBinding.input["ShelfFilter", Json])
         Api.binds(server).definition(LibrarySchema.sdl)"""
    )

    assert(errors.contains("is a ServerBinding, which a server takes and a client does not"), errors)
  }

  test("a Bindings value of shared bindings is what a client takes") {
    val shared = Bindings(Binding.scalar["Date", LocalDate], Binding.enumeration["Genre", Genre])
    val dates  = Api.binds(shared).definition(LibrarySchema.sdl).operation("{ shelves(names: []) { published } }")

    val read: dates.Data => List[Option[LocalDate]] = _.shelves.map(_.published)
  }
}
