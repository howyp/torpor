package net.andimiller.torpor.source.examples

import io.circe.parser.parse

import scala.compiletime.testing.typeCheckErrors

final class WorkspacesSuite extends munit.CatsEffectSuite {

  test("two root fields share one helper that takes the filter record") {
    val query = """{
      workspaces(filter: {status: ACTIVE, seats: {from: 10}}) { name }
      workspace(filter: {ids: ["w2", "w3"]}) { id status }
      all: workspaces { id }
    }"""
    Workspaces.torpor.query(query) match {
      case Left(error) => fail(error.render.mkString("; "))
      case Right(io)   =>
        io.map { response =>
          assertEquals(
            Right(response.toJson),
            parse(
              """{"data":{"workspaces":[{"name":"gamma"}],"workspace":{"id":"w2","status":"ARCHIVED"},"all":[{"id":"w1"},{"id":"w2"},{"id":"w3"}]}}"""
            )
          )
        }
    }
  }

  test("the named types are checked") {
    assertEquals(typeCheckErrors("""val s: Workspaces.sdl.Status = "ACTIVE" """).map(_.message), Nil)
    assert(typeCheckErrors("""val s: Workspaces.sdl.Status = "DELETED" """).nonEmpty)
    assert(typeCheckErrors("""def f(x: Workspaces.sdl.WorkspaceFilters) = x.nope""").exists(_.message.contains("nope")))
    assertEquals(
      typeCheckErrors("""def f(x: Workspaces.sdl.WorkspaceFilters): Option[String] = x.name""").map(_.message),
      Nil
    )
    // a field's arguments have one name, on the field's value
    assertEquals(
      typeCheckErrors("""def f(x: Workspaces.workspace.Args): Option[Workspaces.sdl.WorkspaceFilters] = x.filter""")
        .map(_.message),
      Nil
    )
    assert(typeCheckErrors("""def f(x: Workspaces.sdl.Query_workspace) = x""").nonEmpty, "the flat name is gone")
    assert(typeCheckErrors("""def f(x: Workspaces.workspace.Args) = x.nope""").exists(_.message.contains("nope")))
  }
}
