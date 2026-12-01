package net.andimiller.torpor.source.examples

import cats.effect.IO
import net.andimiller.torpor.core.Member
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.source.{Source, Torpor, resolver}

/** One helper for the filter of two root fields. Its parameter type is a name that the macro gives to the record. */
object Workspaces {

  val sdl = schema.definition("""
    enum Status { ACTIVE ARCHIVED }
    input Range { from: Int to: Int }
    input WorkspaceFilters { name: String status: Status ids: [ID!] seats: Range }
    type Workspace { id: ID! name: String! status: Status! seats: Int! }
    extend type Query {
      workspace(filter: WorkspaceFilters): Workspace
      workspaces(filter: WorkspaceFilters): [Workspace!]!
    }
    """)

  final case class Workspace(id: String, name: String, status: sdl.Status, seats: Int)

  val all = List(
    Workspace("w1", "alpha", "ACTIVE", 5),
    Workspace("w2", "beta", "ARCHIVED", 50),
    Workspace("w3", "gamma", "ACTIVE", 500)
  )

  // `sdl.Range`, `sdl.Status` and `sdl.WorkspaceFilters` are types. No field is written out here.
  def inRange(range: sdl.Range, seats: Int): Boolean = range.from.forall(_ <= seats) && range.to.forall(_ >= seats)

  def isStatus(status: sdl.Status, workspace: Workspace): Boolean = workspace.status == status

  def matching(filter: Option[sdl.WorkspaceFilters]): List[Workspace] =
    all.filter { workspace =>
      filter.forall { f =>
        f.name.forall(_ == workspace.name) &&
        f.status.forall(isStatus(_, workspace)) &&
        f.ids.forall(_.contains(workspace.id)) &&
        f.seats.forall(inRange(_, workspace.seats))
      }
    }

  // To name a field's arguments, bind the field to a val. Its arguments are then `<val>.Args`.
  val workspace  = sdl.Query.workspace
  val workspaces = sdl.Query.workspaces

  def single(args: workspace.Args): IO[Option[Workspace]] = IO.pure(matching(args.filter).headOption)

  def listed(args: workspaces.Args): IO[List[Workspace]] = IO.pure(matching(args.filter))

  val source = Source[IO]("workspaces", sdl)(
    resolver.root[IO](workspace)(single),
    resolver.root[IO](workspaces)((args: workspaces.Args) => listed(args))
  )

  val torpor: Torpor[IO] = Torpor[IO](source)
}
