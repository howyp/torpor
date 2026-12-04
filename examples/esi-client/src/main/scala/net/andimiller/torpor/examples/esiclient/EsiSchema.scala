package net.andimiller.torpor.examples.esiclient

/** The schema that the ESI example serves, copied from its golden file,
  * `examples/esi/src/test/resources/full.graphqls`. When the server's schema changes, copy the file again: the compiler
  * then checks each operation against the new schema, and `EveDirectorySuite` fails until the copy is the same as the
  * file.
  */
object EsiSchema {
  inline val sdl = """
    type Alliance {
      id: ID!
      name: String!
      ticker: String!
    }

    type Character {
      id: ID!
      name: String!
      corporation: Corporation!
      groups: [Group!]!
    }

    type Constellation {
      id: ID!
      name: String!
      region: Region!
    }

    type Corporation {
      id: ID!
      name: String!
      ticker: String!
      alliance: Alliance
    }

    union Group = Corporation | Alliance

    type Query {
      character(id: ID, name: String): Character
      characters(ids: [ID!]!): [Character!]!
      route(origin: ID!, destination: ID!, flag: String): [SolarSystem!]
    }

    type Region {
      id: ID!
      name: String!
    }

    type SolarSystem {
      id: ID!
      name: String!
      constellation: Constellation!
    }
  """
}
