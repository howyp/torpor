package net.andimiller.torpor.source.examples

import cats.effect.IO
import io.circe.Json
import io.circe.parser.parse
import net.andimiller.torpor.core.Response

final class LibrarySuite extends munit.CatsEffectSuite {

  private def run(query: String): IO[Response] =
    Library.torpor(new Library.Backend).query(query) match {
      case Left(error) => IO.raiseError(new RuntimeException(error.render.mkString("; ")))
      case Right(io)   => io
    }

  private def json(text: String): Json = parse(text).fold(e => fail(e.message), identity)

  test("a set of branches is one collection: the same fields, resolved by the same functions") {
    run("""{
      branchSet(ids: ["b1", "b3"]) { branches { name } genres book(id: "k2") { title } }
      branch(id: "b2") { genres book(id: "k1") { title } }
    }""").map { response =>
      assertEquals(
        response.toJson,
        json("""{"data":{
          "branchSet":{"branches":[{"name":"Central"},{"name":"Quay"}],"genres":["crime","travel"],"book":{"title":"Emma"}},
          "branch":{"genres":["crime","poetry"],"book":{"title":"Dune"}}}}""")
      )
    }
  }

  test("node and collection return one of several classes, with no JSON and no __typename in the value") {
    run("""{
      a: node(id: "b2") { __typename id ... on Branch { name genres } }
      b: node(id: "k3") { __typename id ... on Book { title } }
      c: node(id: "nothing") { id }
      one: collection(ids: ["b3"]) { __typename ... on Branch { name genres } ... on BranchSet { genres } }
      two: collection(ids: ["b1", "b2"]) { __typename ... on Branch { name } ... on BranchSet { branches { name } genres } }
    }""").map { response =>
      assertEquals(
        response.toJson,
        json(
          """{"data":{
          "a":{"__typename":"Branch","id":"b2","name":"North","genres":["crime","poetry"]},
          "b":{"__typename":"Book","id":"k3","title":"Ulysses"},
          "c":null,
          "one":{"__typename":"Branch","name":"Quay","genres":[]},
          "two":{"__typename":"BranchSet","branches":[{"name":"Central"},{"name":"North"}],"genres":["crime","poetry","travel"]}}}"""
        )
      )
    }
  }

  test("a union of two classes that are a Scala union type") {
    run("""{
      branch(id: "b1") {
        has: loan(book: "k1") { __typename ... on Loan { book days } ... on NotHeld { missing } }
        hasNot: loan(book: "k2") { __typename ... on Loan { book days } ... on NotHeld { missing } }
      }
    }""").map { response =>
      assertEquals(
        response.toJson,
        json("""{"data":{"branch":{
          "has":{"__typename":"Loan","book":"k1","days":7},
          "hasNot":{"__typename":"NotHeld","missing":["k2"]}}}}""")
      )
    }
  }

  test("a failure that a client can act on has its own code") {
    run("""{ missing: branch(id: "b9") { name } present: branch(id: "b1") { name } }""").map { response =>
      assertEquals(response.data, json("""{"missing":null,"present":{"name":"Central"}}"""))
      assertEquals(
        response.errors.toList.map(e => (e.code, e.message)),
        List((Library.BranchNotFoundCode, "Branch b9 was not found."))
      )
    }
  }

  test("a field selected on an interface, with no fragment: a resolver on one type and a plain value on another") {
    run("""{
      one: collection(ids: ["b3"]) { __typename genres branches { name } book(id: "k2") { title } }
      two: collection(ids: ["b1", "b2"]) { __typename genres branches { name } loan(book: "k1") { ... on Loan { days } } }
      node(id: "k1") { id }
    }""").map { response =>
      assertEquals(
        response.toJson,
        json("""{"data":{
          "one":{"__typename":"Branch","genres":[],"branches":[{"name":"Quay"}],"book":{"title":"Emma"}},
          "two":{"__typename":"BranchSet","genres":["crime","poetry","travel"],"branches":[{"name":"Central"},{"name":"North"}],
            "loan":{"days":14}},
          "node":{"id":"k1"}}}""")
      )
    }
  }

  test("the plan for an interface field has a node for each type that resolves it, and none for a plain value") {
    val plan = Library.torpor(new Library.Backend).plan("""{ collection(ids: ["b1"]) { branches { name } genres } }""")
    assertEquals(
      plan.map(_.nodes.map(_.field.render).sorted),
      Right(List("Branch.branches", "Branch.genres", "BranchSet.genres", "Query.collection"))
    )
  }
}
