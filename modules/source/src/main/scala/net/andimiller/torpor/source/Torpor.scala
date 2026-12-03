package net.andimiller.torpor.source

import cats.data.{Chain, NonEmptyChain}
import cats.effect.Concurrent
import cats.effect.std.UUIDGen
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import net.andimiller.hedgehogs.dag.visitor.*
import net.andimiller.hedgehogs.dag.visitor.DagVisitor.RunMode
import net.andimiller.hedgehogs.dag.visitor.circe.DagSnapshotCodecs.*
import net.andimiller.torpor.core.*
import net.andimiller.torpor.schema.{
  Executable,
  Schema,
  SchemaFingerprint,
  SdlFragment,
  TypeKind,
  ValidationError,
  Validated
}
import net.andimiller.torpor.snapshot.{Revision, RunId, SnapshotStore, StoreError, StoredRun}
import net.andimiller.torpor.snapshot.Codecs.*

import scala.concurrent.duration.*

/** A failed request, before or during planning. */
enum QueryError {
  case Validation(errors: NonEmptyChain[ValidationError])
  case Planning(errors: NonEmptyChain[PlanError])

  def render: List[String] =
    this match {
      case Validation(errors) => errors.toChain.toList.map(_.render)
      case Planning(errors)   => errors.toChain.toList.map(_.render)
    }
}

/** Sources that are composed: `Torpor[IO]((charactersSource, universeSource))`. It validates, plans and runs requests.
  * Nothing here can fail for a reason that the compiler could see, so there is no step at startup.
  */
sealed class Torpor[F[_]: Concurrent] private[source] (private[source] val parts: Torpor.Parts[F]) {
  import parts.*

  private val F = Concurrent[F]

  protected def rebuild(parts: Torpor.Parts[F]): Torpor[F] = new Torpor[F](parts)

  /** How a resolver's failure reads to a client: a message and a code. The default hides everything but bad input. */
  def withErrors(mapper: (FieldCoordinate, Throwable) => F[HookError]): Torpor[F] =
    rebuild(parts.copy(onError = Some(mapper)))

  /** The largest plan that a request can have. A request with a larger plan is refused before any resolver runs. */
  def withLimits(limits: Planner.Limits): Torpor[F] = rebuild(parts.copy(limits = limits))

  /** Spans and timings, for each plan node and for each query. */
  def withHooks(hooks: Hooks[F]): Torpor[F] = rebuild(parts.copy(hooks = hooks))

  /** The merged schema. It is built one time, when the sources are composed, and each `with…` keeps it. */
  val schema: Schema = parts.schema

  /** The object types that a union or an interface can be. An object type is not in this map. */
  private lazy val members: Map[String, List[String]] =
    schema.types.values.collect {
      case tpe if tpe.kind == TypeKind.UnionType     => tpe.name -> tpe.unionMembers
      case tpe if tpe.kind == TypeKind.InterfaceType =>
        tpe.name -> schema.types.values.toList
          .filter(t => t.kind == TypeKind.ObjectType && t.interfaces.contains(tpe.name))
          .map(_.name)
    }.toMap

  /** The SDL type that the field at a coordinate returns. */
  private def typeOf(coordinate: FieldCoordinate): String =
    schema.types(coordinate.parentType).fields.find(_.name == coordinate.field).get.tpe.named

  private lazy val executor = new Executor[F](resolvers, objects, leaves, members, typeOf, onError, hooks)

  def plan(
      query: String,
      operationName: Option[String] = None,
      variables: Map[String, Value] = Map.empty
  ): Either[QueryError, Plan] =
    validated(query, operationName).flatMap(planOf(_, variables))

  private def validated(query: String, operationName: Option[String]): Either[QueryError, Validated] =
    Executable.validate(schema, query, operationName).leftMap(QueryError.Validation(_))

  private def planOf(validated: Validated, variables: Map[String, Value]): Either[QueryError, Plan] =
    Planner.buildWith(schema, validated, variables, limits, readers).leftMap(QueryError.Planning(_))

  /** The whole request path: validate, plan, run. An operation that selects introspection fields only is answered from
    * the schema: it has no plan, and no resolver runs.
    */
  def query(
      query: String,
      operationName: Option[String] = None,
      variables: Map[String, Value] = Map.empty
  ): Either[QueryError, F[Response]] =
    validated(query, operationName).flatMap { validated =>
      Executable.introspection(schema, validated, variables) match {
        case Some(Right(answer)) => Right(timed(query)(F.unit.map(_ => answer())))
        case Some(Left(reasons)) =>
          // a variable that does not fit refuses the request, as it does for an operation that has a plan
          val whys = NonEmptyChain.fromSeq(reasons).getOrElse(NonEmptyChain.one("a variable does not fit"))
          Left(QueryError.Planning(whys.map(PlanError(PlanErrorKind.InvalidValue, _, validated.operation.origin))))
        case None                => planOf(validated, variables).map(plan => timed(query)(run(plan)))
      }
    }

  /** Runs a plan. A plan that this server made has its arguments. A plan from somewhere else, such as one that was read
    * from JSON, gets them here, and fails if a binding refuses one.
    */
  def run(plan: Plan): F[Response] =
    Planner.readArguments(plan, readers) match {
      case Right(ready)  => executor.run(ready)
      case Left(refused) => F.raiseError(new InvalidInputException(refused.toChain.toList.mkString("; ")))
    }

  private def timed(query: String)(response: F[Response]): F[Response] =
    F.unit.flatMap { _ =>
      val started = System.nanoTime()
      response.flatTap(_ => hooks.onQuery(query, (System.nanoTime() - started).nanos))
    }

  // ---- a run that can suspend: used by `Durable` only ----

  private[source] type Snapshot = DagSnapshot[NodeId, PlanNode, NodeResult, Json, Unit]

  /** `Left` is a run that suspended: its snapshot as JSON, and the handle of each node that waits. */
  private[source] def startRun(plan: Plan): F[Either[(Json, Map[String, Json]), Response]] =
    SuspendableDagVisitor
      .start(executor.suspendable(plan), RunMode.Flow)(executor.graphOf(plan))
      .map(outcome(plan, _))

  /** The outer `Left` is a snapshot that this server cannot read. `plan` has its arguments. */
  private[source] def resumeRun(
      plan: Plan,
      snapshot: Json,
      payloads: Map[String, Json]
  ): F[Either[String, Either[(Json, Map[String, Json]), Response]]] =
    snapshot.as[Snapshot] match {
      case Left(error) => F.pure(Left(error.getMessage))
      case Right(run)  =>
        SuspendableDagVisitor
          .resume(executor.suspendable(plan))(run, payloads.map { case (id, payload) => NodeId(id) -> payload })
          .map(result => Right(outcome(plan, result)))
    }

  private def outcome(
      plan: Plan,
      result: RunResult[NodeId, PlanNode, NodeResult, Json, Unit]
  ): Either[(Json, Map[String, Json]), Response] =
    result match {
      case RunResult.Finished(done)      => Right(executor.assemble(plan, done.nodeMap))
      case RunResult.Suspended(snapshot) =>
        Left(
          (
            snapshot.asJson,
            snapshot.graph.nodeMap.collect { case (id, NodeState.Waiting(_, handle)) => id.value -> handle }
          )
        )
    }

  /** The snapshot codec for a node result picks the codec of the resolver that made it, by the coordinate it carries.
    */
  private given Encoder[NodeResult] = Encoder.instance { r =>
    val codec = codecs(r.source -> r.field)
    Json.obj(
      "source" := r.source,
      "field"  := r.field,
      "values" := r.values.map { case (path, value) =>
        Json.obj("path" := path, "value" := (if (value == null) Json.Null else codec.encode(value)))
      },
      "errors" := r.errors.toList
    )
  }

  private given Decoder[NodeResult] = Decoder.instance { c =>
    for {
      source <- c.get[String]("source")
      field  <- c.get[FieldCoordinate]("field")
      codec   = codecs(source -> field)
      values <- c.get[List[Json]]("values")
                  .flatMap(_.traverse { entry =>
                    for {
                      path  <- entry.hcursor.get[List[PathSegment]]("path")
                      json  <- entry.hcursor.get[Json]("value")
                      value <- if (json.isNull) Right(null)
                               else codec.decode(json).leftMap(io.circe.DecodingFailure(_, c.history))
                    } yield path -> value
                  })
      errors <- c.get[List[FieldError]]("errors")
    } yield NodeResult(source, field, values, Chain.fromSeq(errors))
  }
}

/** What `Torpor.durable` gives: a server whose runs can suspend. The compiler found a codec for each result type, so a
  * run can be stored and read again.
  */
final class DurableTorpor[F[_]: Concurrent] private[source] (parts: Torpor.Parts[F]) extends Torpor[F](parts) {

  override protected def rebuild(parts: Torpor.Parts[F]): DurableTorpor[F] = new DurableTorpor[F](parts)

  override def withErrors(mapper: (FieldCoordinate, Throwable) => F[HookError]): DurableTorpor[F] =
    rebuild(parts.copy(onError = Some(mapper)))

  override def withLimits(limits: Planner.Limits): DurableTorpor[F] = rebuild(parts.copy(limits = limits))

  override def withHooks(hooks: Hooks[F]): DurableTorpor[F] = rebuild(parts.copy(hooks = hooks))

  /** Runs that suspend are kept in `store`, and can resume in a different process. */
  def durable(store: SnapshotStore[F])(using UUIDGen[F]): Durable[F] = new Durable[F](this, store)
}

/** Durable runs. A run that suspends is stored. A resume claims the run before it runs anything, so of two callers that
  * resume one run, one runs it and the other gets `Conflict`.
  *
  * The limits, the hooks and the error mapper of the server apply to a durable run as they apply to a request.
  */
final class Durable[F[_]: Concurrent: UUIDGen] private[source] (torpor: Torpor[F], store: SnapshotStore[F]) {
  private val F = Concurrent[F]

  private lazy val schemaHash = SchemaFingerprint.of(torpor.schema)

  def start(
      query: String,
      operationName: Option[String] = None,
      variables: Map[String, Value] = Map.empty
  ): F[Either[QueryError, RunOutcome]] =
    torpor.plan(query, operationName, variables) match {
      case Left(error) => F.pure(Left(error))
      case Right(plan) =>
        torpor.startRun(plan).flatMap {
          case Right(response)           => F.pure(Right(RunOutcome.Finished(response)))
          case Left((snapshot, waiting)) =>
            // a random id: it is unique across processes, and it cannot be guessed. A run id is the token to resume.
            UUIDGen[F].randomUUID.map(uuid => RunId(uuid.toString)).flatMap { runId =>
              // a stored plan has its literal arguments only, in each store: a resume reads them again
              store.create(runId, StoredRun(schemaHash, plan.withArguments(Map.empty), snapshot, Revision(1))).flatMap {
                case Left(error) => F.raiseError(new IllegalStateException(error.render))
                case Right(_)    => F.pure(Right(RunOutcome.Suspended(runId, waiting)))
              }
            }
        }
    }

  def resume(runId: RunId, payloads: Map[String, Json]): F[Either[ResumeError, RunOutcome]] =
    store.claim(runId).flatMap {
      case Left(error)    => F.pure(Left(ResumeError.Store(error)))
      case Right(claimed) =>
        // from here, this caller owns the run. Each way out ends the claim: the run is deleted, or stored again.
        def release: F[Unit] = store.replace(runId, claimed.revision, claimed.copy(claimed = false)).void

        if (claimed.schemaHash != schemaHash)
          release.as(Left(ResumeError.SchemaDrift(runId, claimed.schemaHash, schemaHash)))
        else
          Planner.readArguments(claimed.plan, torpor.parts.readers) match {
            case Left(refused) => release.as(Left(ResumeError.Arguments(runId, refused.toChain.toList)))
            case Right(plan)   => resumed(runId, claimed, plan, payloads, release)
          }
    }

  private def resumed(
      runId: RunId,
      claimed: StoredRun,
      plan: Plan,
      payloads: Map[String, Json],
      release: F[Unit]
  ): F[Either[ResumeError, RunOutcome]] =
    torpor.resumeRun(plan, claimed.run, payloads).onError(_ => release).flatMap {
      case Left(detail)                     =>
        release.as(Left(ResumeError.Store(StoreError.Corrupt(runId, detail))))
      case Right(Right(response))           =>
        store.delete(runId, claimed.revision).as(Right(RunOutcome.Finished(response)))
      case Right(Left((snapshot, waiting))) =>
        store.replace(runId, claimed.revision, claimed.copy(run = snapshot, claimed = false)).map {
          case Left(error) => Left(ResumeError.Store(error))
          case Right(_)    => Right(RunOutcome.Suspended(runId, waiting))
        }
    }
}

object Torpor {

  /** `Torpor[IO]((charactersSource, universeSource))`, in any order. It does not compile if the fragments do not merge,
    * if a field does not have exactly one resolver in the source that declares it, if a result does not fit its SDL
    * type, or if a key function reads a Scala type that is not the type that another source returns for its parent.
    *
    * `objectTypes` says which member of a union or an interface each class is that a resolver returns there:
    * `ObjectType["Loan", OnLoan]` or `ObjectType.sealedTrait["Lending", LendingState]`, each written in the file that
    * defines its class, or a tuple of them. A class that a resolver returns as an object type needs no `ObjectType`.
    * With one, an incremental build checks the composition again after a change to the class.
    */
  inline def apply[F[_]](
      inline sources: Matchable,
      inline objectTypes: Tuple | ObjectType[?, ?] | ObjectType.SealedTrait[?, ?] = EmptyTuple
  )(using
      concurrent: Concurrent[F]
  ): Torpor[F] =
    ${ ComposeMacro.plain[F]('sources, 'objectTypes, 'concurrent) }

  /** The same, for a server whose runs can suspend. It also does not compile if a result type has no codec. */
  inline def durable[F[_]](
      inline sources: Matchable,
      inline objectTypes: Tuple | ObjectType[?, ?] | ObjectType.SealedTrait[?, ?] = EmptyTuple
  )(using
      concurrent: Concurrent[F]
  ): DurableTorpor[F] =
    ${ ComposeMacro.durable[F]('sources, 'objectTypes, 'concurrent) }

  /** Everything that a server holds. The compose macro gives what makes the first six; the `with…` methods set the
    * others.
    */
  private[source] final case class Parts[F[_]](
      schema: Schema,
      resolvers: Map[(String, FieldCoordinate), Resolver[F]],
      readers: Planner.Readers,
      objects: Map[(String, Class[?]), ObjectAccess],
      leaves: Map[FieldCoordinate, Any => Json],
      codecs: Map[(String, FieldCoordinate), SnapshotCodec],
      onError: Option[(FieldCoordinate, Throwable) => F[HookError]],
      limits: Planner.Limits,
      hooks: Hooks[F]
  )

  private def parts[F[_]: Concurrent](
      sources: List[Source[F, ?, ?, ?]],
      objects: Map[(String, Class[?]), ObjectAccess],
      leaves: Map[FieldCoordinate, Any => Json],
      codecs: Map[(String, FieldCoordinate), SnapshotCodec]
  ): Parts[F] =
    Parts[F](
      schema = merged(sources.map(s => SdlFragment(s.id, s.sdl))),
      resolvers =
        sources.flatMap(s => s.entries.map { case (coordinate, resolver) => (s.id -> coordinate) -> resolver }).toMap,
      readers =
        sources.flatMap(s => s.readers.map { case (coordinate, reader) => (s.id -> coordinate) -> reader }).toMap,
      objects = objects,
      leaves = leaves,
      codecs = codecs,
      onError = None,
      limits = Planner.Limits.none,
      hooks = Hooks.noop[F]
    )

  /** The compiler has merged these fragments and has checked the result, so the merge here only makes the schema as a
    * value. It runs one time for a server. A `Left` here is a defect of Torpor, not of the application.
    */
  private def merged(fragments: List[SdlFragment]): Schema =
    Schema.merge(fragments) match {
      case Right(schema) => schema
      case Left(errors)  =>
        throw new IllegalStateException(
          "Torpor composed these sources in the compiler, but cannot merge them now. This is a defect of Torpor: " +
            errors.toChain.toList.map(_.render).mkString("; ")
        )
    }

  // called by the code that the compose macro generates
  def build[F[_]: Concurrent](
      sources: List[Source[F, ?, ?, ?]],
      objects: Map[(String, Class[?]), ObjectAccess],
      leaves: Map[FieldCoordinate, Any => Json]
  ): Torpor[F] =
    new Torpor[F](parts(sources, objects, leaves, Map.empty))

  def buildDurable[F[_]: Concurrent](
      sources: List[Source[F, ?, ?, ?]],
      objects: Map[(String, Class[?]), ObjectAccess],
      leaves: Map[FieldCoordinate, Any => Json],
      codecs: Map[(String, FieldCoordinate), SnapshotCodec]
  ): DurableTorpor[F] =
    new DurableTorpor[F](parts(sources, objects, leaves, codecs))
}
