# Supported

This file tells what Torpor does, feature by feature. A feature that is not in this file fails with an error that names it. Nothing works in part without an error.

## When each check runs

Torpor checks everything that depends only on your SDL and your resolvers when your code compiles. It checks a request when the request arrives.

| When | What is checked |
| --- | --- |
| A fragment compiles | The SDL of the fragment parses. It has no query, no directive definition, and no directive that Torpor does not support. |
| `Torpor[F]((…))` compiles | The fragments merge. The merged SDL is a valid schema. Each field that needs a resolver has one resolver. Each result fits its SDL type. Each key function reads a class that the parent returns. |
| A request arrives | The query is valid for the schema. The variables and arguments have the correct types. The plan is inside the limits. |
| A run resumes | The snapshot was made by the same schema. No other resume has the run. |

## The schema

| Feature | State |
| --- | --- |
| One fragment for each source, in `schema.definition("""…""")` | yes |
| `extend type` across sources, for objects, interfaces, unions, enums and input objects | yes |
| Root types: `Query` and `Mutation` made from extensions; an explicit `schema { … }` block | yes |
| One source owns a type. A second definition is an error with both positions. | yes |
| A field declared two times is an error with both positions | yes |
| Each merge error has `source:line:column`. One run reports all errors. | yes |
| The type-system rules of the specification | yes: Sangria applies them, and Torpor adds the four that Sangria does not have |
| A field that `extend interface` adds, and that each implementer adds with `extend type` in the same source, with the same type and arguments: one resolver, on the interface, serves it for every implementer | yes |
| A resolver for such a field on an implementer as well | no: a compile error that names the interface's resolver. To give the implementer its own, declare the field in another source. |
| A field that two unrelated interfaces each add, served by one resolver | no: a schema error that names both interfaces |
| `@deprecated` and `@specifiedBy` in SDL | yes |
| Other directives in SDL, and directive definitions | no: a schema error with the position |
| Descriptions | yes: in introspection and in the golden file |
| Subscriptions root | no |

The four rules that Torpor adds:

- An object or an interface declares each field of an interface that it implements.
- An object declares each interface that its interface implements.
- Each operation has a different root type.
- No type has the name of a built-in scalar.

## Fragments as types

| Feature | State |
| --- | --- |
| Each field is a typed value, such as `pets.Query.pets`. A field that the SDL does not declare does not compile. | yes |
| The arguments of a field as a type: `val field = pets.Query.pets; field.Args` | yes |
| A nullable argument is an `Option`. A non-null argument with a default is not. | yes |
| Each input object and enum of the fragment as a named type, such as `pets.Paging` | yes |
| An enum as a union of string literals | yes |
| `Binding.scalar`: a custom scalar, an enum or `ID` as a Scala type, with the circe codec of that type | yes |
| `Binding.enumeration`: an enum as a Scala enum, with no codec. The macro checks the cases against the SDL values. | yes |
| `ServerBinding.input`: an input object as a Scala type, with its circe `Decoder` | yes |
| `ServerBinding.result`: a Scala type that a result field of a built-in scalar can have, with its circe `Encoder`. One scalar can have more than one. | yes |
| `Bindings(…)`: the bindings of an application as one value, which each fragment takes with `schema.binds(bindings)` | yes |
| A fragment can take a binding for a type that it does not declare | yes |
| Two sources that bind one SDL type to different Scala types | no: a compile error that names both sources |
| Two sources with two binding values for one SDL type, of the same Scala type | no: refused when the server is made, because the compiler cannot compare their codecs |
| A fragment that uses another fragment, with `schema.uses(other)`, reads its enums and input objects as types. It does not get its bindings. | yes |
| An input object that refers to itself | the part that repeats is circe `Json`, unless the input object has a binding |
| A custom scalar with no binding | no: a compile error. For JSON as it is, bind it to `io.circe.Json`. |
| An argument of a scalar with no binding in the fragment, or of a type that the fragment does not know, in a field that the fragment must resolve | no: a compile error that names the type and says what to give |
| The same, in a field that the fragment only declares | a type that cannot be read; a resolver that takes it does not compile |

## Sources and composition

| Feature | State |
| --- | --- |
| `resolver.root`: a root field, with its arguments | yes |
| `resolver.field(…).key(…).batch(…)`: an extension field, with a batch of keys and its arguments | yes |
| `optionalKey`: a parent that can have no key | yes |
| `resolver.suspending`: a root field that can stop the run | yes |
| A result is a Scala value with no codec. Torpor reads the members that the SDL declares. | yes |
| A field held by a case field, or by a public member with no parameters: a `val`, a `def`, or a forwarder that `export` makes | yes |
| A result of an object type that is not a case class | no: a compile error |
| A member that the SDL does not declare, for use as a key | yes |
| A result field of a built-in scalar is its own Scala type: `Int`, `Double`, `String` or `Boolean`. `Short`, `Byte` and `Float` are also accepted. | yes |
| A domain type for a built-in scalar, with a `ServerBinding.result` | yes |
| A domain type for a built-in scalar with no `ServerBinding.result`, or a `Long` for an `Int` | no: a compile error that says which binding to give |
| A result field of an enum with no binding is one of its values as a string literal | yes: a `String` is a compile error |
| One class for more than one SDL type, such as `Connection[Pet]` and `Connection[Owner]` | yes |
| A union or an interface: the `ObjectType` of each class says which member it is | yes |
| A Scala union type as a result, such as `Cat \| Dog` | yes |
| `Member`: names the member when the class does not show it. The composition takes it after the sources. | yes |
| A `Member` that names a type that is not in the union, or that no result uses | no: a compile error |
| A result field of a bound scalar or enum must be the bound Scala type, and the binding writes it | yes |
| A generic class as a member of a union | no |
| One message for each mistake when the sources do not compose | yes |

## Requests

| Feature | State |
| --- | --- |
| The validation rules of the specification | yes: Sangria applies them. Each error has the name of the rule, such as `UndefinedField`, and a position. |
| Operation selection by name | yes |
| Variables, SDL defaults and input coercion | yes: Sangria applies the rules of the specification |
| An enum value in a variable as a JSON string | yes |
| A custom scalar as an argument: a string, a number or a boolean | yes |
| A custom scalar as an argument: an object or a list | no |
| A value that a binding refuses, in a literal or in a variable | the request is refused before a resolver runs |
| `@skip` and `@include` | yes, when the plan is made |
| `@defer` and `@stream` | no: refused as unknown directives |
| Introspection | yes: an operation of introspection fields only. Sangria answers it, and no resolver runs. |
| `__schema` or `__type` next to a field that a source resolves | no: refused with `Unsupported` |
| `__typename` | yes, in all positions |
| Subscriptions | no: refused with `Unsupported` |
| The root fields of a mutation run one after the other | no: they run at the same time |
| `maxDepth` and `maxFields` | yes: checked on the plan. The planner stops when the plan has more than `maxFields` fields |

Torpor removes one violation that Sangria gives incorrectly: an inline fragment with no type condition, on a field that is nullable or a list.

## Plans

- A field that a source adds with `extend type` is a node. A field in the definition of a type is read from the value that the parent node returned. A root field is always a node.
- A plan has literal values only. Sangria substitutes the variables, fills the defaults and coerces the values before the plan is made.
- Fragments are expanded and merged by response key before a selection set is used. So the batches do not depend on the text of the query.
- A field that is selected on an interface has one node for each type that resolves it. The types whose field the interface's resolver serves are one node, which runs that resolver with one batch for all of their values.
- Mutation root fields are independent nodes. They run at the same time, not one after the other as the specification says.
- Two aliases of the same field are two nodes. The call is made two times, and the answer is correct.

## Execution

- One node is one batch call. Torpor reads a key from each parent value, removes the duplicates, and sends the keys one time.
- A key with no result is a `MISSING_KEY` error at the path of the field, with `null` data.
- A resolver that fails gives an error at each position that it served. The other data stays.
- A key function that throws for one parent gives an error at that position. The other positions get their values.
- A codec that throws for one value gives an `UPSTREAM_UNAVAILABLE` error at that position, with `null` data. So does a value of a class that the composition did not see, such as a subclass of a result class.
- `withErrors` gives each failure its message and code. The default codes are `UPSTREAM_UNAVAILABLE`, `MISSING_KEY` and `INVALID_INPUT`.
- An error path is the absolute response path: response keys and list indexes.
- A null in a non-null field moves up to the nearest nullable parent. The error keeps the path of the field.
- Values stay Scala values between resolvers. Torpor writes JSON for the response and for a snapshot only.

## Hooks, limits and HTTP

| Feature | State |
| --- | --- |
| `Hooks[F]`: a span and a timing for each node, and a timing for each query | yes |
| Two sets of hooks compose | yes: hooks only observe |
| Authorization | no: check access in your resolvers, or in the setup function of the HTTP route |
| `withLimits`: `maxDepth` and `maxFields` | yes |
| `POST /graphql`: JSON body, variables and `operationName` | yes |
| GraphQL errors as status 200 | yes |
| A setup function for each request, to put the caller in an `IOLocal` | yes |

## Durable runs

| Feature | State |
| --- | --- |
| `Torpor.durable[F]((…))`: needs a circe codec for each class that a resolver returns | yes |
| `Step.suspend` and `Step.complete` in a `resolver.suspending` | yes |
| `SnapshotStore` in memory | yes |
| `SnapshotStore` in Postgres, with skunk | yes, but not tested against a database. The DDL is in `torpor-snapshot.sql`. |
| A resume claims the run before it does work: one writer for each run | yes |
| A run id is a random UUID | yes |
| The limits, hooks and error function apply to a durable run | yes |
| A fingerprint of the schema in each snapshot. A resume refuses a different schema. | yes |
| A resume reads the arguments of the stored plan again. It is refused if a binding now refuses one. | yes |
| A run continues after a restart of the process | yes |
| An extension field that suspends | no: root fields only |
| The caller and its claims in the snapshot. Resume tokens with a time limit. | no |
| `@defer`, SSE, and an HTTP endpoint to resume a run | no |

## Tools

| Feature | State |
| --- | --- |
| `torpor-testkit`: `GoldenGraphqlsTest` writes the merged schema to a file, and fails with a diff when it changes | yes |
| `torpor-explain`: `Explain.mermaid` and `Explain.report` | yes |
| `torpor-relay`: `Connection[A]`, `PageInfo` and `PageArgs` | yes |

## Client

`torpor-client` checks an operation when the code that states it compiles, and runs it over HTTP.

| Feature | State |
| --- | --- |
| The document validated against the schema, with the validator of the server | yes |
| A document from literals and `inline val`s with `s"…"` | yes |
| The schema as a constant, `Api.definition(…)`: a literal or an `inline val` | yes |
| The schema parsed one time for each compiler, for all the operations that use it | yes |
| The response type made from the document, as a record with a member for each selected field | yes |
| Fields that can be null, and fields that a fragment, `@skip` or `@include` can omit, read as `Option` | yes |
| A union or an interface: `__typename` as the names of its types, and a view for each type (`asShelter`) | yes. The client adds `__typename` to the document that it sends. |
| `Binding.scalar` and `Binding.enumeration`, the same values that the server takes | yes, in both directions |
| `ClientBinding.field["Pet.id", PetId]`: the Scala type of one field of the response | yes |
| A `ServerBinding` given to the client | a compile error |
| A custom scalar with no binding | a compile error |
| Variables given by name and checked against the declared ones. `None` is not sent, and `null` is sent as null. | yes |
| A variable of a bound type given as its Scala type, and written by its binding | yes |
| Input objects written with `input(…)` or a case class, and checked against the input type | yes |
| A list of input objects with different fields | yes |
| Variables kept as Scala values until the client sends them | yes |
| Errors in the response raised as `GraphQLFailure`, with the data that the server sent with them | yes |
| Subscriptions, `@defer` and persisted queries | no |

## Limits that you must know

- A `resolver.suspending` runs again in a different process, possibly days later. It cannot use the credentials of the caller.
- A deploy that changes the schema stops the runs that are suspended. There is no migration of snapshots.
- A node suspends as a whole. `Pet.owner` cannot suspend for one pet of ten.
- A binding of `ID` is for the arguments of its fragment only. Results of the type `ID` are not checked against it.
- A leaf is written by its binding, or as the Scala type of its built-in scalar. The composition does not look for an `Encoder`. A durable server still finds the codec of each result type where the sources are composed.
