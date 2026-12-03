# Torpor

Contract-first, type-safe GraphQL library for Scala 3.

You write the schema as SDL, and the compiler checks it against your resolvers. A service that compiles has a valid schema, one resolver for each field that needs one, and Scala values that fit their SDL types. Each extension field takes a batch of keys, so a query makes one call for each node, not one call for each row. When a backend is slow, a durable run stops, keeps its state in a store, and continues when the work is done, days later if necessary. Torpor is built on cats-effect and [hedgehogs](https://github.com/andimiller/hedgehogs).

## Contents

- [Key Concepts](#key-concepts)
    - [The schema is the contract](#the-schema-is-the-contract)
    - [Sources implement the schema with Resolvers](#sources-implement-the-schema-with-resolvers)
    - [Sources can be composed, with built-in batching](#sources-can-be-composed-with-built-in-batching)
    - [An object type says which member a class is](#an-object-type-says-which-member-a-class-is)
    - [The compiler checks the composition](#the-compiler-checks-the-composition)
    - [Arguments have the types of the SDL](#arguments-have-the-types-of-the-sdl)
    - [A plan is data](#a-plan-is-data)
    - [A run can outlive the request](#a-run-can-outlive-the-request)
    - [Errors are values](#errors-are-values)
- [Getting started](#getting-started)
    - [1. Add the dependencies](#1-add-the-dependencies)
    - [2. Write the schema](#2-write-the-schema)
    - [3. Write the sources](#3-write-the-sources)
    - [4. Serve the schema](#4-serve-the-schema)
    - [5. Write the golden file](#5-write-the-golden-file)
    - [6. Look at the generated schema](#6-look-at-the-generated-schema)
    - [7. Explain a plan](#7-explain-a-plan)
- [Examples](#examples)
- [Status](#status)
- [What Torpor is not](#what-torpor-is-not)
- [Modules](#modules)
- [Build](#build)
- [Glossary](#glossary)

## Key Concepts

### The schema is the contract

Define your schema via SDL text directly in your source code. The compiler validates each SDL fragment and turns it into types that your resolvers work with directly. Schemas are parsed, validated and types generated at compile time without any code generation. The same SDL is the contract with your clients: a test writes the merged schema to a golden file, and each client checks its operations against that file when it compiles. Your Scala types do not know about GraphQL. In a code-first library, the schema is the graph of resolvers, so a type gets an effect field each time a value becomes lazy.

```scala mdoc:invisible
import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.unsafe.implicits.global
import io.circe.{Codec, Encoder, Json}
import java.time.LocalDate
import net.andimiller.torpor.core.{Binding, Bindings, FieldError, HookError, ObjectType, Step}
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.snapshot.{RunId, SnapshotStore}
import net.andimiller.torpor.source.{Source, Torpor, resolver}
```

```scala mdoc:silent
// Define a new schema fragment
val pets = schema.definition("""
  extend type Query { # Make a root 'pets' field
    pets: [Pet!]!     # available to query
  }
  type Pet {      # Define the new type 'Pet', with
    id: ID!       # fields 'id' and 'name'
    name: String!
  }
  """)
```

### Sources implement the schema with Resolvers

A source combines an SDL fragment with its backend implementation. Torpor calls a resolver only when a query selects its field, making hydration lazy. A resolver returns your Scala values. They need no codec and no knowledge of GraphQL: Torpor reads each field that the SDL declares from the member of the same name.

```scala mdoc:invisible
// What the samples name but do not show
final case class Owner(name: String)
final case class Report(total: Int)
object Report {
  def from(payload: Json): Report = Report(payload.hcursor.get[Int]("total").getOrElse(0))
}
final class PetNotFound extends RuntimeException
enum Species { case DOG, CAT }
object PetStore {
  def impl[F[_]]: PetStore[F] = new PetStore[F] { def loadAll: F[List[Pet]] = ??? }
}
object OwnerStore {
  def impl[F[_]]: OwnerStore[F] = new OwnerStore[F] {
    def loadByIds(ids: NonEmptyList[String]): F[Map[String, Owner]] = ???
  }
}
extension (store: PetStore[IO]) {
  def find(species: Option[String], first: Int, after: Option[String]): IO[List[Pet]] = store.loadAll
}
object warehouse {
  def submit(species: Option[String]): IO[String] = IO.pure("job-1")
}
given Codec[Pet]    = Codec.forProduct3("id", "name", "ownerId")(Pet.apply)(pet => (pet.id, pet.name, pet.ownerId))
given Codec[Report] = Codec.forProduct1("total")(Report.apply)(_.total)
val reports = schema.definition("""
  type Report { total: Int! }
  extend type Query { adoptionReport(species: String): Report }
  """)
val store: SnapshotStore[IO]     = SnapshotStore.inMemory[IO].unsafeRunSync()
val query: String                = "{ adoptionReport { total } }"
val runId: RunId                 = RunId("run")
val payloads: Map[String, Json]  = Map.empty
```

```scala mdoc:silent
// Our Scala type for a pet. 'ownerId' is not in the SDL: it is the key for the owner
final case class Pet(id: String, name: String, ownerId: String)

// Our backend which can get the list of pets
trait PetStore[F[_]] {
  def loadAll: F[List[Pet]]
}
val petStore = PetStore.impl[IO]

// Add a Source for the 'pets' schema
val petsSource =
  Source[IO](
    id = "pets", // A unique name for the source
    sdl = pets)( // Points to the SDL we defined
      resolver.root[IO]( // A resolver matching a root field
        pets.Query.pets  // The SDL field, presented by Torpor as a typed value
      )(_ => petStore.loadAll) // Wire the query to our backend implementation
  )
```

### Sources can be composed, with built-in batching

Multiple sources can be combined into a single schema. Sources can add extra fields to already-declared types via `extend type`. Resolvers for extension fields are the key to batching - allowing all values to be retrieved at the same time once the parent is. A batch function takes a `NonEmptyList` of keys and returns a `Map`. There is no form that takes one key, so an N+1 query cannot occur. The key function reads the Scala value that the parent resolver returned, not its JSON.

```scala mdoc:silent
// Define a second fragment, which adds a field to 'Pet'
val owners = schema.definition("""
  type Owner {        # Define the new type 'Owner'
    name: String!
  }
  extend type Pet {   # Add a field to 'Pet', which
    owner: Owner      # the 'pets' source declares
  }
  """)

// Our backend which can get many owners in one call
trait OwnerStore[F[_]] {
  def loadByIds(ids: NonEmptyList[String]): F[Map[String, Owner]]
}
val ownerStore = OwnerStore.impl[IO]

// Add a Source for the 'owners' schema
val ownersSource =
  Source[IO](
    id = "owners", // A unique name for the source
    sdl = owners)( // Points to the SDL we defined
      resolver
        .field[IO](  // A resolver for a field added to another type
          owners.Pet.owner   // The extra SDL field added by our extension
      )
      .key(
        (pet: Pet) => // The pet as resolved by our original `petsSource`
          pet.ownerId // The field used to find the owner
      )
      .batch(
        (_, ownerIds) => // The owner IDs, all batched together
          ownerStore.loadByIds(ownerIds) // How to find the owner in our backend
      )
  )

// Compose both sources, with compiler checking that dependencies between them are satisfied
val torpor =
  Torpor[IO]((petsSource, ownersSource))
```

### An object type says which member a class is

Where the type of a field is an object type, a class needs nothing more: the composition checks the fields of the class against that type. Where the type of a field is a union or an interface, the response must say which member each value is. Torpor does not look at the name of a class for this. `ObjectType["Reservation", OnHold]` says that the class `OnHold` is the SDL object type `Reservation`. The composition takes these values after the sources: one value, or a tuple of them.

`ObjectType.sealedTrait["Lending", LendingState]` says that a sealed type is an SDL union or interface, and that each case is the member of the same name. For a case whose name is not the name of its member, give an `ObjectType` too. The composition checks that each case is a member, and that each member has a case.

```scala mdoc:silent
// Define a union of two object types
val lending = schema.definition("""
  type Loan { book: String! }
  type Reservation { position: Int! }
  union Lending = Loan | Reservation
  extend type Query { lending(book: String!): Lending }
  """)

// The cases of a sealed type, and their object types, in one file
sealed trait LendingState
final case class Loan(book: String) extends LendingState
final case class OnHold(position: Int) extends LendingState

val lendingTypes = (
  ObjectType.sealedTrait["Lending", LendingState], // The union, and each case by its name
  ObjectType["Reservation", OnHold]                // A case with a different name
)

// A resolver can return the sealed type, or a Scala union type such as 'Loan | OnHold'
val lendingSource = Source[IO]("lending", lending)(
  resolver.root[IO](lending.Query.lending)(args => IO.pure(Option[LendingState](Loan(args.book))))
)

val lendingServer = Torpor[IO](lendingSource, lendingTypes)
```

Write each `ObjectType` in the file that defines its class. It records a digest of that file in its type, so each change to the class changes its type, and the compiler checks the composition again, also in an incremental build. An `ObjectType` in another file does not compile, for a class of the same module. A class of another module or of a library can have its `ObjectType` anywhere.

A class that a resolver returns only as an object type can also have an `ObjectType`, which must name that object type. Without one, an incremental build can miss a change to the fields of a class in another file. A full build finds it.

An `ObjectType` is not a binding. It reads and writes nothing, and it goes to the composition, not to a fragment. The composition is where Torpor checks what each resolver returns, against the merged schema: a member of a union, or an implementer of an interface, can be in another fragment. Each value of a union or an interface is the member that the `ObjectType` of its class names, so one class cannot be two members of one union or interface.

### The compiler checks the composition

`Torpor[IO]((…))` merges the fragments and checks them against the resolvers when your code compiles. Everything that depends only on the SDL and the resolvers is checked there, and is not checked again when the service starts or when a request arrives. Each of these is a compile error, with one message for each mistake:

- The merged SDL is not a valid GraphQL schema.
- Two sources define the same type, or the same field.
- A field that needs a resolver has none, or has two.
- A resolver returns a class whose members do not fit the SDL type: a field is absent, or it has the wrong type.
- A key function reads a class that the parent resolver does not return.
- A result field of a bound type does not have the bound Scala type.
- A result field of a built-in scalar has a Scala type that is not its own and has no result binding, such as a `Long` for an `Int`.
- A result field of an enum with no binding is a `String`, not one of the values of the enum.
- A class that a resolver returns as a union or an interface has no `ObjectType`, or its `ObjectType` names no member, or two members.
- A class with an `ObjectType` is returned where the field has a different object type.
- A sealed type in `ObjectType.sealedTrait` has a case that is not a member, or the union or interface has a member with no case.

A request is checked at runtime, because it comes from a client: Torpor validates each query against the schema before it makes a plan.

### Arguments have the types of the SDL

A resolver gets the arguments of its field as a value that Torpor types from the SDL. You do not write a class for them. A nullable argument is an `Option`, a list is a `List`, and an input object is a record with one member for each field. To name the type, bind the field to a `val` and write `field.Args`.

```scala mdoc:silent
// Define a fragment with arguments, an enum and an input object
val shop = schema.definition("""
  enum Species { DOG CAT }  # An enum for the 'species' argument
  input Paging {            # An input object for the 'page' argument
    first: Int! = 10        # A field with a default
    after: String
  }
  extend type Query {
    pets(species: Species, page: Paging): [Pet!]!
  }
  """)

// Bind the field to a val to name the type of its arguments
val petsField = shop.Query.pets

def findPets(args: petsField.Args): IO[List[Pet]] =
  petStore.find(
    species = args.species,                   // Option["DOG" | "CAT"]
    first = args.page.fold(10)(_.first),      // Option[Paging], and 'first' is an Int
    after = args.page.flatMap(_.after)        // 'after' is an Option[String]
  )
```

An enum is a union of its values as string literals, and an `ID` is a `String`. A binding gives an SDL type a Scala type of yours. Put the bindings of your application in one `Bindings` value, and give it to each fragment with `binds`:

```scala mdoc:silent
// The bindings of the application, in one value
val bindings = Bindings(
  Binding.scalar["Date", LocalDate],       // 'Date' is a LocalDate, with the circe codec of LocalDate
  Binding.enumeration["Species", Species]  // 'Species' is a Scala enum, by the names of its cases
)

// Define a fragment that declares the two types
val common = schema
  .binds(bindings)     // The bindings of the application
  .definition("""
  scalar Date
  enum Species { DOG CAT }
  """)

// Define a fragment that reads the two types in its arguments. It takes the same bindings
val adoptions = schema
  .binds(bindings)
  .definition("""
  extend type Query {
    adoptions(since: Date, species: Species): [Pet!]!   # 'since' is an Option[LocalDate] in a resolver
  }
  """)
```

A binding is a value, not a given, and it has its own codec. These rules keep it clear which Scala type an SDL type is:

- The sources of one server must agree on each binding. Two sources that bind one SDL type must take the same binding value, because the compiler cannot compare two codecs. Sources that take two values do not compile, also when the Scala types are the same. So make the `Bindings` value a `val` of an object or a class, and give that `val` to each fragment.
- A custom scalar must have a binding. For JSON as it is, write `Binding.scalar["Json", io.circe.Json]`.
- An argument of a type that the fragment does not know is a compile error in a field that the fragment must resolve. For a scalar, give its binding. For an enum or an input object with no binding, name the fragment that declares it with `uses`.
- A binding of `ID` is for the arguments of the fragment that takes it.

A binding works in both directions. A result field of a bound type must have the bound Scala type, and the binding writes it.

A result field of a built-in scalar has the Scala type of that scalar: `Int`, `Double`, `String` or `Boolean`. A result field of an enum with no binding is one of its values, with the type that the fragment gives the enum. For a type of yours, give a result binding. Torpor does not look for an `Encoder` where the sources are composed, so a given there cannot change what a client gets.

```scala mdoc:silent
// Our Scala type for the id of a pet, with its circe Encoder
final case class PetId(value: String)
object PetId {
  given Encoder[PetId] = Encoder[String].contramap(_.value)
}

val resultBindings = Bindings(
  Binding.result["ID", PetId]  // A result field of type 'ID' can be a PetId, written by the Encoder of PetId
)
```

One built-in scalar can have more than one result binding. A result binding does not change the type of an argument.

`uses` is for one thing: an enum or an input object that another fragment declares, with no binding.

```scala mdoc:silent:nest
// 'filters' declares an input object with no binding
val filters = schema.definition("""
  input Paging { first: Int! = 10 after: String }
  """)

val pets = schema
  .uses(filters)       // To read 'Paging' as a type
  .definition("""
  extend type Query { pets(page: Paging): [Pet!]! }
  """)
```

### A plan is data

Torpor generates plans as a graph of dependencies. At query time, Torpor validates the request, generates a plan, and then executes it. Plans are optimised for parallelism and batching; non-dependent nodes in the plan are run concurrently, and dependent nodes apply batching. Plans can be inspected with `Explain`, and are durable to allow for long-running requests. A plan is plain data: the executor runs it, a durable run stores it, and Explain draws it. What you inspect is what runs.

For example, this query:

```graphql
{
  pets { owner { name } vet { name } }
  shelters { name }
}
```

has a plan with four nodes:

```mermaid
flowchart LR
  pets["Query.pets"] -->|ownerIds| owner["Pet.owner"]
  pets -->|vetIds| vet["Pet.vet"]
  shelters["Query.shelters"]
```

- `Query.pets` and `Query.shelters` may start at the same time.
- `Pet.owner` and `Pet.vet` need ids from `Query.pets`. These start when `Query.pets` is resolved, and they run at the same time.

### A run can outlive the request

A resolver can stop the whole run with `Step.suspend(handle)`. Torpor then keeps the plan, the finished nodes and the handles in a `SnapshotStore`, in memory or in Postgres. Later, a webhook resumes the run, in a different process if necessary. A resume claims the run in the store before it does any work, so when two webhooks try to resume the same run, only one of them runs it. You do not need a workflow engine.

```scala mdoc:silent
// A resolver that starts a job, then stops the run until the job is done
val reportsSource =
  Source[IO](
    id = "reports",
    sdl = reports)(
      resolver.suspending[IO](
        reports.Query.adoptionReport // The SDL field
      )(args =>
        warehouse.submit(args.species)         // Start the job, and
          .map(jobId => Step.suspend(jobId))   // stop the run with a handle
      )((jobId, payload) =>                    // Later: the handle, and the payload of the webhook
        IO.pure(Step.complete(Report.from(payload)))
      )
  )

// Compose for durable runs, and give the runs a store
val durable =
  Torpor
    .durable[IO]((petsSource, reportsSource))
    .durable(store)

durable.start(query)             // Finished(response), or Suspended(runId, waiting)
durable.resume(runId, payloads)  // Continue a run with the payload for each handle
```

A snapshot is the one place where Torpor writes your values as JSON. So `Torpor.durable` needs a circe `Encoder` and `Decoder` for each class that a resolver returns, and the compiler asks for them. Each snapshot has a fingerprint of the schema, and a resume refuses a run that a different schema made.

### Errors are values

Failed resolvers do not cause a whole query to fail, instead returning partial failures, with an error at the path of each field that the resolver could not serve. One function decides how a failure reads to a client:

```scala mdoc:silent
// Give each failure a message and a code. The executor adds the path
val withCodes =
  torpor.withErrors((field, failure) =>
    failure match {
      case _: PetNotFound => IO.pure(HookError(message = "No such pet", code = "PET_NOT_FOUND"))
      case _              => IO.pure(HookError(message = "internal error", code = FieldError.UpstreamUnavailable))
    }
  )
```

## Getting started

This guide makes a small pet shop server from the two sources in Key Concepts, and a third source for shelters. It serves the schema over HTTP, writes the schema to a golden file, and prints the plan for a query.

Torpor needs Scala 3.3 or later, cats-effect 3, circe 0.14 and http4s 0.23. In the samples, replace `@VERSION@` with the Torpor release that you use.

### 1. Add the dependencies

```scala
libraryDependencies ++= Seq(
  "net.andimiller" %% "torpor-source"       % "@VERSION@",
  "net.andimiller" %% "torpor-macros"       % "@VERSION@",
  "net.andimiller" %% "torpor-http"         % "@VERSION@",
  "net.andimiller" %% "torpor-explain"      % "@VERSION@",
  "org.http4s"     %% "http4s-ember-server" % "0.23.30",            // or a different http4s server
  "net.andimiller" %% "torpor-testkit"      % "@VERSION@" % Test
)
```

### 2. Write the schema

Put the fragments in an object, so that the server and the golden test in step 5 can both use them.

```scala mdoc:reset:silent
import net.andimiller.torpor.macros.schema

// The schema: one fragment for each source
object PetshopSchema {
  val pets = schema.definition("""
    extend type Query { # Make a root 'pets' field
      pets: [Pet!]!     # available to query
    }
    type Pet {          # Define the new type 'Pet', with
      id: ID!           # fields 'id' and 'name'
      name: String!
    }
    """)

  val owners = schema.definition("""
    type Owner {        # Define the new type 'Owner'
      name: String!
    }
    extend type Pet {   # Add a field to 'Pet', which
      owner: Owner      # the 'pets' source declares
    }
    """)

  val shelters = schema.definition("""
    extend type Query {     # Make a root 'shelters' field
      shelters: [Shelter!]! # available to query
    }
    type Shelter {          # Define the new type 'Shelter'
      name: String!
    }
    """)
}
```

### 3. Write the sources

This step uses backends that keep their data in memory. In your service, they call your databases or other services.

```scala mdoc:silent
import cats.data.NonEmptyList
import cats.effect.IO
import net.andimiller.torpor.source.*

// Our Scala types, with no codecs. 'ownerId' is not in the SDL: it is the key for the owner
final case class Pet(id: String, name: String, ownerId: String)
final case class Owner(name: String)
final case class Shelter(name: String)

// Our backends
trait PetStore[F[_]] {
  def loadAll: F[List[Pet]]
}
trait OwnerStore[F[_]] {
  def loadByIds(ids: NonEmptyList[String]): F[Map[String, Owner]]
}
trait ShelterStore[F[_]] {
  def loadAll: F[List[Shelter]]
}

// In-memory backends for this example
val petStore = new PetStore[IO] {
  def loadAll: IO[List[Pet]] =
    IO.pure(List(Pet("1", "Rex", "alice"), Pet("2", "Tom", "bob"), Pet("3", "Fido", "alice")))
}
val ownerStore = new OwnerStore[IO] {
  private val owners = Map("alice" -> Owner("Alice"), "bob" -> Owner("Bob"))
  def loadByIds(ids: NonEmptyList[String]): IO[Map[String, Owner]] =
    IO.pure(ids.toList.flatMap(id => owners.get(id).map(id -> _)).toMap)
}
val shelterStore = new ShelterStore[IO] {
  def loadAll: IO[List[Shelter]] =
    IO.pure(List(Shelter("Northside Rescue"), Shelter("Harbour Animal Home")))
}

// A Source for the 'pets' fragment
val petsSource =
  Source[IO](
    id = "pets",              // A unique name for the source
    sdl = PetshopSchema.pets  // Points to the SDL we defined
  )(
    resolver.root[IO](              // A resolver matching a root field
      PetshopSchema.pets.Query.pets // The SDL field, presented by Torpor as a typed value
    )(_ => petStore.loadAll)        // Wire the query to our backend
  )

// A Source for the 'owners' fragment
val ownersSource =
  Source[IO](
    id = "owners",              // A unique name for the source
    sdl = PetshopSchema.owners  // Points to the SDL we defined
  )(
    resolver
      .field[IO](                      // A resolver for a field added to another type
        PetshopSchema.owners.Pet.owner // The extra SDL field added by our extension
      )
      .key(
        (pet: Pet) =>   // The pet as resolved by the 'pets' source
          pet.ownerId   // The field used to find the owner
      )
      .batch(
        (_, ownerIds: NonEmptyList[String]) => // The owner ids, all batched together
          ownerStore.loadByIds(ownerIds)       // How to find the owners in our backend
      )
  )

// A Source for the 'shelters' fragment
val sheltersSource =
  Source[IO](
    id = "shelters",              // A unique name for the source
    sdl = PetshopSchema.shelters  // Points to the SDL we defined
  )(
    resolver.root[IO](                      // A resolver matching a root field
      PetshopSchema.shelters.Query.shelters // The SDL field, presented by Torpor as a typed value
    )(_ => shelterStore.loadAll)            // Wire the query to our backend
  )

// Compose the sources. This compiles only if each field has one resolver, each result fits its SDL type,
// and each key function reads the Scala type that another source returns
val petshop: Torpor[IO] =
  Torpor[IO]((petsSource, ownersSource, sheltersSource))
```

### 4. Serve the schema

```scala mdoc:silent
import cats.effect.{IO, IOApp}
import com.comcast.ip4s.*
import net.andimiller.torpor.http.TorporHttp
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.implicits.*

object PetshopServer extends IOApp.Simple {
  def run: IO[Unit] =
    EmberServerBuilder
      .default[IO]
      .withPort(port"8080")
      .withHttpApp(TorporHttp.routes(petshop).orNotFound) // Serve POST /graphql
      .build
      .useForever
}
```

Run `PetshopServer`, then send a query:

```bash
curl -s localhost:8080/graphql \
  -H 'Content-Type: application/json' \
  -d '{"query": "{ pets { name owner { name } } shelters { name } }"}'
```

The response, formatted:

```json
{
  "data": {
    "pets": [
      { "name": "Rex",  "owner": { "name": "Alice" } },
      { "name": "Tom",  "owner": { "name": "Bob" } },
      { "name": "Fido", "owner": { "name": "Alice" } }
    ],
    "shelters": [
      { "name": "Northside Rescue" },
      { "name": "Harbour Animal Home" }
    ]
  }
}
```

Torpor makes three calls for this query: one to the pets `loadAll`, one to the shelters `loadAll`, and one to `loadByIds` with the ids `alice` and `bob`. Rex and Fido have the same owner, so Torpor sends `alice` one time only. The query `{ pets { name } }` makes one call only, because it does not select `owner` or `shelters`.

### 5. Write the golden file

Add a test that writes the merged schema to a file:

```scala mdoc:silent
import java.nio.file.Paths
import net.andimiller.torpor.testkit.GoldenGraphqlsTest

final class PetshopSchemaTest extends GoldenGraphqlsTest {
  def fragments       = List(PetshopSchema.pets, PetshopSchema.owners, PetshopSchema.shelters) // The fragments to merge
  override def golden = Paths.get("src/test/resources/petshop.graphqls")                       // Where to write them
}
```

If the file does not exist, the test writes it. Review the file and commit it. After that, the test fails with a diff when the schema changes.

### 6. Look at the generated schema

The first run of the test writes this file:

```graphql
type Owner {
  name: String!
}

type Pet {
  id: ID!
  name: String!
  owner: Owner
}

type Query {
  pets: [Pet!]!
  shelters: [Shelter!]!
}

type Shelter {
  name: String!
}
```

The file has no `extend type`. Torpor merges each extension into the type that it extends, and makes the `Query` type because no fragment declares it. The types are in the order of their names. The `#` comments are not in the file. This file is the contract that you give to the teams that call your server.

### 7. Explain a plan

`Explain` prints the plan for a query, but does not run it. Use it to see the calls that a query will make.

```scala mdoc:silent
import net.andimiller.torpor.explain.Explain

// Print the plan for a query, without running it
def explain(query: String): String =
  petshop.plan(query) match {                                             // Check the query, and make the plan
    case Left(error) => error.render.mkString("\n")
    case Right(plan) => Explain.mermaid(plan) + "\n\n" + Explain.report(plan) // Draw it, and count its calls
  }

println(explain("{ pets { name owner { name } } shelters { name } }"))
```

It prints:

```text
flowchart LR
  n0["pets: Query.pets"]
  n1["owners: Pet.owner"]
  n2["shelters: Query.shelters"]
  n0 --> n1

depth 3, 6 fields, 3 calls over 2 level(s)
level 1: pets x1 (Query.pets); shelters x1 (Query.shelters)
level 2: owners x1 (Pet.owner)
```

The first part is a Mermaid flowchart, with one node for each batch call:

```mermaid
flowchart LR
  n0["pets: Query.pets"]
  n1["owners: Pet.owner"]
  n2["shelters: Query.shelters"]
  n0 --> n1
```

`Query.shelters` has no edge: it needs no keys from another node, so it runs at the same time as `Query.pets`. `Pet.owner` needs the owner ids from `Query.pets`, so it starts when `Query.pets` is done.

The report gives the depth of the query, the number of fields it selects, and the number of calls. Then it gives one line for each level: the sources at that level, their number of calls, and their fields.

## Examples

The repository has two complete services. Both serve ESI, the public API of EVE Online.

| Example | Contents |
| --- | --- |
| [`examples/esi`](examples/esi) | A Torpor server with three sources, lazy hydration, a route that fans out over many levels, a `POST /explain` route, and tests that count the calls of each query |
| [`examples/esi-caliban`](examples/esi-caliban) | The same service, written with Caliban. Compare it with `examples/esi` to see the differences between the two libraries. Its tests count the calls of each query, which shows why the batch signature matters. |

## Status

These features work now:

| Feature | What works |
| --- | --- |
| SDL | A fragment for each source, `extend type` across sources, and merge errors with `source:line:column`. A fragment can use another fragment, with `schema.uses(filters)`, to read its enums and input objects as types. |
| Compile-time checks | `schema.definition("""…""")` validates a fragment and gives its fields as typed values. A field that the SDL does not declare does not compile. `Torpor[F]((…))` checks the merged schema, the resolver for each field, the shape of each result, and each key function. See [The compiler checks the composition](#the-compiler-checks-the-composition). |
| Validation | All the validation rules of the GraphQL specification. Each error names the rule that refused the query. |
| Arguments | Typed from the SDL, with no classes to write. Variables, SDL defaults and input coercion follow the specification. |
| Bindings | `Binding.scalar`, `Binding.enumeration` and `Binding.input` give an SDL type a Scala type, with its codec. `Binding.result` gives a built-in scalar one more Scala type for its result fields. Each fragment takes the `Bindings` of the application, and the sources must agree on each binding. A bound type is checked and written on output. |
| Planner | A query becomes a graph of batch calls. The plan has literal argument values only. |
| Batched arguments | The arguments of each field come to the batch function one time for each set of arguments |
| Unions and interfaces | Fragments with type conditions, and `__typename` in all positions. The `ObjectType` of each class says which member it is. A resolver can return a sealed type or a Scala union type, such as `Cat \| Dog`. |
| Null bubbling | A null in a non-null field moves up to the nearest nullable parent. The error keeps the path of the field. |
| Executor | One call for each node. A node starts when the node that gives its keys is done. Values stay Scala values between resolvers. Errors are values, with response paths. |
| Errors | `withErrors`: one function gives each failure its message and code |
| Hooks | `Hooks[F]`: a span and a timing for each node, and a timing for each query. Hooks only observe, so two sets always compose. |
| Limits | `maxDepth` and `maxFields` |
| Durable runs | Suspend and resume, with a `SnapshotStore` in memory or in Postgres. One resume only can claim a run. |
| HTTP | `POST /graphql`, with GraphQL errors as status 200, and a setup function for each request |
| Tools | Introspection, `Explain.mermaid` and `Explain.report` |
| Relay | `torpor-relay`: `Connection[A]`, `PageInfo` and `PageArgs` |

Torpor does not do authorization. Check access in your resolvers, or in the setup function of the HTTP route.

These features are not built yet:

- The root fields of a mutation run at the same time. The specification says that they run one after the other.
- `@defer`, `@stream`, SSE, and an HTTP endpoint to resume a durable run. You resume a run from your own code only.
- Subscriptions. Extension fields that suspend. Timeouts for each node, cost metrics, and a cache across levels.
- Directives in SDL, other than `@deprecated` and `@specifiedBy`.
- A custom scalar whose argument value is an object or a list.
- Integration tests for the Postgres store. The contract of the store is tested against the in-memory store.
- Scala 2.13. A Scala 2.13 service uses Torpor over HTTP.

[SUPPORT.md](SUPPORT.md) has the details of each feature.

## What Torpor is not

- **Not a federation gateway.** Sources are modules in your process, not remote GraphQL services.
- **Not a SQL engine.** If your data is relational and the shape of the query is important, use [Grackle](https://github.com/typelevel/grackle).
- **Not only for one effect type.** `Torpor[F]` works for any `F[_]: Concurrent`.
- **Not a code generator.** [Caliban](https://github.com/ghostdogpr/caliban) generates code.
- **Not complete.** [docs/roadmap.md](docs/roadmap.md) tells what comes next.

## Modules

| Module | Contents |
| --- | --- |
| `torpor-core` | Plan data, the executor, response assembly, `Binding`, `Hooks` |
| `torpor-schema` | SDL merge, the schema model, and the checks of a query |
| `torpor-macros` | `schema.definition("""…""")` |
| `torpor-source` | `Source`, the resolver DSL, `Torpor`, the planner, and durable runs |
| `torpor-snapshot` | Snapshot codecs, and `SnapshotStore` in memory and in Postgres (skunk) |
| `torpor-explain` | The Mermaid plan and the report of calls for each level |
| `torpor-relay` | Relay `Connection` and `PageInfo` slicing |
| `torpor-http` | The http4s route, and the setup function for each request |
| `torpor-testkit` | The golden test for the merged schema |

Torpor uses [Sangria](https://sangria-graphql.github.io/) for the parts of GraphQL that the specification defines: the parser, the type system, the validation rules, input coercion, introspection and SDL rendering. Torpor does composition, plans, batched execution and durable runs. Sangria is an implementation detail: no public signature of Torpor has a Sangria type, and a test checks this.

## Build

```bash
sbt test
```

Torpor builds with Scala 3.3 LTS on the JVM.

## Glossary

This documentation uses each term below with one meaning only.

| Term | Meaning |
| --- | --- |
| schema | The SDL that defines the types and fields that clients can query |
| fragment | One part of the schema, written as SDL in `schema.definition("""…""")` |
| source | A fragment and the resolvers for the fields that it must resolve, with a unique `id` |
| resolver | The function that gets the values of a field from your backend |
| root field | A field of `Query` or `Mutation`. Its resolver gets the arguments of the field. |
| extension field | A field that a source adds to a type with `extend type`. Its resolver gets a batch of keys. |
| key function | The function that reads a key from each parent value, for example `pet.ownerId` |
| batch | All the different keys for one node, given to the resolver in one call |
| compose | To put sources together with `Torpor[IO]((…))`. The compiler checks the merged schema against the resolvers. |
| binding | A value that says which Scala type an SDL scalar, enum or input object is, with the code that reads and writes it. Each fragment takes the bindings of the application. |
| object type | `ObjectType["Loan", OnLoan]`: a value that says which SDL object type a class is. The composition takes it, and uses it to tell the member of a union or an interface. |
| merged schema | The one schema that Torpor makes from all the fragments |
| golden file | The merged schema in one `.graphqls` file, written by a test |
| plan | The graph of dependencies that Torpor makes from a valid request |
| node | One batch call in a plan |
| level | The depth of a node in a plan. `Explain` groups nodes by level. |
| run | One execution of a plan |
| `Explain` | The module that prints a plan, but does not run it |
| durable run | A run that can stop, keep its state in a store, and continue later. Use it for long-running requests. |
