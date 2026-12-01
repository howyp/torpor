package net.andimiller.torpor.source.examples

import io.circe.parser.parse

final class PagingSuite extends munit.CatsEffectSuite {

  test("one generic class is two SDL types, and a key is read from a value inside it") {
    val query = """{
      pets(first: 2) { __typename edges { __typename cursor node { __typename name owner { name } } } pageInfo { hasNextPage endCursor } }
      owners(first: 1, after: "o1") { __typename edges { __typename node { name } } pageInfo { hasNextPage } }
      scores { __typename label items }
      names { __typename label items }
    }"""
    Paging.torpor.query(query) match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            Right(response.toJson),
            parse("""{"data":{
              "pets":{"__typename":"PetConnection",
                "edges":[
                  {"__typename":"PetEdge","cursor":"p1","node":{"__typename":"Pet","name":"Rex","owner":{"name":"Alice"}}},
                  {"__typename":"PetEdge","cursor":"p2","node":{"__typename":"Pet","name":"Tom","owner":{"name":"Bob"}}}],
                "pageInfo":{"hasNextPage":true,"endCursor":"p2"}},
              "owners":{"__typename":"OwnerConnection",
                "edges":[{"__typename":"OwnerEdge","node":{"name":"Bob"}}],
                "pageInfo":{"hasNextPage":false}},
              "scores":{"__typename":"Scores","label":"scores","items":[3,1,2]},
              "names":{"__typename":"Names","label":"names","items":["a","b"]}}}""")
          )
          assertEquals(Paging.ownerCalls.get, 1)
        }
    }
  }
}
