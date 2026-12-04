# Torpor example: a client of the ESI server

This example calls the GraphQL server of [`examples/esi`](../esi) with `torpor-client`. It knows only the schema of that server, not its code.

```
sbt "esi/run"
sbt "esiClient/run CCP Bartender"
```

## The schema

[`EsiSchema.scala`](src/main/scala/net/andimiller/torpor/examples/esiclient/EsiSchema.scala) is a copy of the golden file of the server, `examples/esi/src/test/resources/full.graphqls`, as an `inline val`. When the schema of the server changes, copy the file again. The compiler then checks each operation against the new schema. A test fails while the copy is not the same as the file.

## The operations

[`EveDirectory.scala`](src/main/scala/net/andimiller/torpor/examples/esiclient/EveDirectory.scala) has three operations. Each one compiles only if it is valid against the schema, and the compiler makes the type of its response from the fields that it selects.

| Operation | What it shows |
| --- | --- |
| `affiliation` | A variable, a nullable root field, and nested fields that can be null |
| `groups` | A list variable of `ID`, and the union `Group`, read with its views `asCorporation` and `asAlliance` |
| `route` | Two required variables, and an optional variable that is not sent |

ESI ids are numbers, so the client binds `ID` to `Long` with `Binding.scalar["ID", Long]`, as the server does. The ids in variables and in the response are then `Long` values.

`EveDirectory` turns each response into the values that a service needs, such as `"Rex [HEDGE] <The Prickle>"`. It does not declare a case class for a response.

## The tests

[`EveDirectorySuite`](src/test/scala/net/andimiller/torpor/examples/esiclient/EveDirectorySuite.scala) runs the operations against the server of `examples/esi`, in the same process, with a fake ESI behind it. Two tests show operations and variables that do not compile.
