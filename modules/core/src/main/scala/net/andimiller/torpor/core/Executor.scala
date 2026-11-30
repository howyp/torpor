package net.andimiller.torpor.core

import cats.data.{Chain, NonEmptyList}
import cats.effect.Concurrent
import cats.syntax.all.*
import io.circe.Json
import net.andimiller.hedgehogs.DataGraph
import net.andimiller.hedgehogs.dag.visitor.*
import net.andimiller.hedgehogs.dag.visitor.DagVisitor.RunMode

import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}

/** How to read one field of a Scala value. The compose macro generates these: a leaf is encoded where it is read. */
enum FieldAccess                    {
  case Leaf(get: Any => Json)
  case Composite(get: Any => Any)
}

/** How to read one Scala class as one GraphQL object type. A class can be more than one type: `Connection[A]`. */
final case class ObjectAccess(typeName: String, fields: Map[String, FieldAccess])

/** For a durable server only: the codec of one resolver's result type. */
final case class SnapshotCodec(encode: Any => Json, decode: Json => Either[String, Any])

/** What a node produced: Scala values by response path. `null` is an absent value. No JSON. */
final case class NodeResult(
    source: String,
    field: FieldCoordinate,
    values: List[(List[PathSegment], Any)],
    errors: Chain[FieldError]
)

/** Says which member of a union or an interface a Scala class is, when its name does not say and no other resolver
  * shows it. The composition takes it after the sources: `Torpor[IO]((loans, books), Member["Loan", OnLoan])`. It is a
  * value, not a given. The compose macro checks the class against that member.
  */
final class Member[Name <: String, A] private ()

object Member {
  def apply[Name <: String, A]: Member[Name, A] = new Member[Name, A]()
}

/** What the executor runs. Values are Scala values, held as `Any`; the compose macro proved their types. The arguments
  * are the value that the planner read with the fragment of the source.
  */
private[torpor] enum Resolver[F[_]] {
  case Root(run: Any => F[Any])
  case Batch(key: Any => Option[Any], batch: (Any, NonEmptyList[Any]) => F[Map[Any, Any]])
  case Suspending(start: Any => F[Step[Any, Json]], resume: (Json, Json) => F[Step[Any, Json]])
}

/** Runs a plan on Scala values, and writes the response. JSON is written in one place: `assemble`.
  *
  * `members` gives the object types that a union or an interface can be. `typeOf` gives the SDL type that the field at
  * a coordinate returns. Both come from the merged schema, which this module does not know.
  */
final class Executor[F[_]: Concurrent] private[torpor] (
    resolvers: Map[(String, FieldCoordinate), Resolver[F]],
    objects: Map[(String, Class[?]), ObjectAccess],
    leaves: Map[FieldCoordinate, Any => Json],
    members: Map[String, List[String]],
    typeOf: FieldCoordinate => String,
    onError: Option[(FieldCoordinate, Throwable) => F[HookError]],
    hooks: Hooks[F]
) {
  private val F = Concurrent[F]

  /** The span is open while the node runs. The timing is reported after the node ends, also when it suspends. */
  private def observed[A](node: PlanNode)(run: F[A]): F[A] =
    hooks.nodeSpan(node.field, node.level).surround {
      F.unit.flatMap { _ =>
        val started = System.nanoTime()
        run.flatTap(_ => hooks.onNode(node.field, node.level, (System.nanoTime() - started).nanos))
      }
    }

  def run(plan: Plan): F[Response] = {
    val visitor = new SimpleDagVisitor[F, NodeId, PlanNode, NodeResult, Unit] {
      def run(id: NodeId, node: PlanNode, inputs: Map[NodeId, NodeResult]): F[NodeResult] =
        runNode(plan, node, inputs).flatMap {
          case Right(result) => F.pure(result)
          case Left(_)       =>
            F.raiseError(new IllegalStateException(s"${node.field.render} suspended in a run that is not durable"))
        }
    }
    DagVisitor.runConcurrent(visitor, RunMode.Flow)(graphOf(plan)).map(done => assemble(plan, done.nodeMap))
  }

  /** The visitor for a run that can suspend. `Left` from a node is a suspension handle. */
  def suspendable(plan: Plan): SuspendableDagVisitor[F, NodeId, PlanNode, NodeResult, Unit, Json, Json] =
    new SimpleSuspendableDagVisitor[F, NodeId, PlanNode, NodeResult, Unit, Json, Json] {
      def run(id: NodeId, node: PlanNode, inputs: Map[NodeId, NodeResult]): F[StepResult[NodeResult, Json]] =
        runNode(plan, node, inputs).map {
          case Right(result) => StepResult.Complete(result)
          case Left(handle)  => StepResult.Suspend(handle)
        }

      def resume(
          id: NodeId,
          node: PlanNode,
          handle: Json,
          payload: Json,
          inputs: Map[NodeId, NodeResult]
      ): F[StepResult[NodeResult, Json]] = {
        val path = rootPath(plan, node)
        resolvers(node.source -> node.field) match {
          case Resolver.Suspending(_, resume) =>
            observed(node) {
              guarded(resume(handle, payload)).flatMap {
                case Right(Step.Complete(value)) =>
                  F.pure(StepResult.Complete(NodeResult(node.source, node.field, List(path -> value), Chain.empty)))
                case Right(Step.Suspend(next))   => F.pure(StepResult.Suspend(next))
                case Left(t)                     => failure(node, List(path), t).map(StepResult.Complete(_))
              }
            }
          case _                              => F.raiseError(new IllegalStateException(s"${node.field.render} cannot resume"))
        }
      }
    }

  // ---- one node: Scala values in, Scala values out ----

  def graphOf(plan: Plan): DataGraph[NodeId, PlanNode, Unit] =
    plan.nodes.foldLeft(DataGraph.empty[NodeId, PlanNode, Unit]) { (acc, node) =>
      node.dependencies.foldLeft(acc.addNode(node.id, node))((g, dependency) => g.addEdge(dependency, node.id, ()))
    }

  private def rootPath(plan: Plan, node: PlanNode): List[PathSegment] =
    plan.roots.selections
      .collectFirst { case NodeField(key, _, id, _, _) if id == node.id => List(PathSegment.Field(key)) }
      .getOrElse(Nil)

  private def guarded[A](thunk: => F[A]): F[Either[Throwable, A]] =
    try thunk.attempt
    catch { case t: Throwable => F.pure(Left(t)) }

  /** What the client reads for a failure in a node: the error mapper of the application decides, where there is one. */
  private def mapped(node: PlanNode, t: Throwable): F[HookError]  =
    onError match {
      case Some(mapper) => mapper(node.field, t)
      case None         =>
        F.pure(t match {
          case e: InvalidInputException =>
            HookError(Option(e.getMessage).getOrElse("invalid input"), FieldError.InvalidInput)
          case _                        => Executor.internalError
        })
    }

  private def failure(node: PlanNode, paths: List[List[PathSegment]], t: Throwable): F[NodeResult] =
    mapped(node, t).map { error =>
      NodeResult(
        node.source,
        node.field,
        paths.map(_ -> null),
        Chain.fromSeq(paths.map(FieldError(error.message, _, error.code)))
      )
    }

  /** `Left` is a suspension handle. The resolver lookup is total: the macro checked coverage on the merged schema. */
  private def runNode(plan: Plan, node: PlanNode, inputs: Map[NodeId, NodeResult]): F[Either[Json, NodeResult]] =
    observed(node) {
      guarded(resolved(plan, node, inputs)).flatMap {
        case Right(result) => F.pure(result)
        // A failure outside a resolver, such as a parent value that has no accessors. It is an error where the node
        // gets its input, and the node has no values: the rest of the response is not lost.
        case Left(t)       =>
          val parent = node.dependencies.headOption.flatMap(inputs.get)
          val paths  = parent.fold(List(rootPath(plan, node)))(_.values.map(_._1))
          mapped(node, t).map { error =>
            Right(
              NodeResult(
                node.source,
                node.field,
                Nil,
                Chain.fromSeq(paths.map(FieldError(error.message, _, error.code)))
              )
            )
          }
      }
    }

  private def resolved(plan: Plan, node: PlanNode, inputs: Map[NodeId, NodeResult]): F[Either[Json, NodeResult]] = {
    val path      = rootPath(plan, node)
    // total: the server reads the arguments of each node before it runs a plan
    val arguments = plan.arguments(node.id)
    resolvers(node.source -> node.field) match {
      case Resolver.Root(run) =>
        guarded(run(arguments)).flatMap {
          case Right(value) => F.pure(Right(NodeResult(node.source, node.field, List(path -> value), Chain.empty)))
          case Left(t)      => failure(node, List(path), t).map(Right(_))
        }

      case Resolver.Suspending(start, _) =>
        guarded(start(arguments)).flatMap {
          case Right(Step.Complete(value)) =>
            F.pure(Right(NodeResult(node.source, node.field, List(path -> value), Chain.empty)))
          case Right(Step.Suspend(handle)) => F.pure(Left(handle))
          case Left(t)                     => failure(node, List(path), t).map(Right(_))
        }

      case Resolver.Batch(key, batch) =>
        val parentNode = node.dependencies.headOption.flatMap(plan.node)
        val positions  = for {
          parent      <- parentNode.toList
          result      <- inputs.get(parent.id).toList
          (at, value) <- result.values
          position    <- childPositions(value, typeOf(parent.field), parent.selectionSet, at, node.id)
        } yield position
        // The parent is the Scala value its resolver returned, so there is no decode that can fail. The key function
        // is code of the application: where it throws for one parent, that position has an error and the others run.
        val read       = positions.map { case (at, parent) => at -> Try(key(parent)).toEither }
        val keyed      = read.collect { case (at, Right(k)) => at -> k }
        val unreadable = read.collect { case (at, Left(t)) => at -> t }.traverse { case (at, t) =>
          mapped(node, t).map(error => at -> FieldError(error.message, at, error.code))
        }
        unreadable.flatMap { refused =>
          val nulls = refused.map(_._1 -> (null: Any))
          val errs  = Chain.fromSeq(refused.map(_._2))
          NonEmptyList.fromList(keyed.collect { case (_, Some(k)) => k }.distinct) match {
            case None       =>
              F.pure(Right(NodeResult(node.source, node.field, keyed.map(_._1 -> null) ++ nulls, errs)))
            case Some(keys) =>
              guarded(batch(arguments, keys)).flatMap {
                case Left(t)        =>
                  failure(node, keyed.map(_._1), t).map(result =>
                    Right(result.copy(values = result.values ++ nulls, errors = result.errors ++ errs))
                  )
                case Right(results) =>
                  val values = keyed.map {
                    case (at, None)    => (at, null, Chain.empty[FieldError])
                    case (at, Some(k)) =>
                      results.get(k) match {
                        case Some(value) => (at, value, Chain.empty[FieldError])
                        case None        =>
                          (at, null, Chain.one(FieldError(s"no result for key '$k'", at, FieldError.MissingKey)))
                      }
                  }
                  F.pure(
                    Right(
                      NodeResult(
                        node.source,
                        node.field,
                        values.map(v => v._1 -> v._2) ++ nulls,
                        values.foldMap(_._3) ++ errs
                      )
                    )
                  )
              }
          }
        }
    }
  }

  // ---- walking Scala values with the generated accessors ----

  private def present(value: Any): Any = value match {
    case null | None => null
    case Some(inner) => present(inner)
    case other       => other
  }

  /** The accessors for a value. The plan says which SDL type is expected where the value is, and that decides. The
    * class of the value matters only for a union or an interface, where it says which member the value is.
    */
  private def access(expected: String, value: Any): ObjectAccess =
    members
      .getOrElse(expected, List(expected))
      .iterator
      .flatMap(objectType => objects.get(objectType -> value.getClass))
      .nextOption()
      .getOrElse(throw new IllegalStateException(s"no accessors for ${value.getClass.getName} as $expected"))

  private def applies(appliesTo: List[String], typeName: String): Boolean =
    appliesTo.isEmpty || appliesTo.contains(typeName)

  private def childPositions(
      value: Any,
      expected: String,
      selectionSet: SelectionSet,
      path: List[PathSegment],
      childId: NodeId
  ): List[(List[PathSegment], Any)] =
    present(value) match {
      case null               => Nil
      case items: Iterable[?] =>
        items.toList.zipWithIndex.flatMap { case (item, index) =>
          childPositions(item, expected, selectionSet, path :+ PathSegment.Index(index), childId)
        }
      case obj                =>
        // A value that cannot be read has no position for the child, and the other values have theirs. It is not an
        // error here: the response reports it one time, at the path of that value, when it is written.
        Try(access(expected, obj)).toOption.toList.flatMap { accessors =>
          selectionSet.selections.flatMap {
            case InlineField(key, field, selections, tpe, appliesTo) if applies(appliesTo, accessors.typeName)  =>
              accessors.fields(field) match {
                case FieldAccess.Composite(get) =>
                  Try(get(obj)).toOption.toList.flatMap { inner =>
                    childPositions(inner, tpe.named, selections, path :+ PathSegment.Field(key), childId)
                  }
                case FieldAccess.Leaf(_)        => Nil
              }
            case NodeField(key, _, id, _, appliesTo) if id == childId && applies(appliesTo, accessors.typeName) =>
              List((path :+ PathSegment.Field(key)) -> obj)
            case _                                                                                              => Nil
          }
        }
    }

  // ---- the response: the only place that writes JSON ----

  def assemble(plan: Plan, results: Map[NodeId, NodeResult]): Response = {
    val nulls = List.newBuilder[FieldError]
    var known = results.values.flatMap(_.errors.toList).map(_.path).toSet

    def noteNull(path: List[PathSegment]): Unit =
      if (!known(path)) {
        known += path; nulls += FieldError("null value in non-null field", path, FieldError.NullInNonNull)
      }

    // A value that cannot be written is an error at its path, and null there. It is not one more "null value" error.
    def unwritable(tpe: TypeRef, path: List[PathSegment]): (Json, Boolean) = {
      known += path
      nulls += FieldError(Executor.internalError.message, path, Executor.internalError.code)
      (Json.Null, tpe.isNonNull)
    }

    // `write` is code of the application: an accessor and the codec of a binding
    def leaf(write: => Json, tpe: TypeRef, path: List[PathSegment]): (Json, Boolean) =
      Try(write) match {
        case Failure(_)                                    => unwritable(tpe, path)
        case Success(json) if json.isNull && tpe.isNonNull => noteNull(path); (Json.Null, true)
        case Success(json)                                 => (json, false)
      }

    // `accessors` is null at the root, where there is no parent value
    def selection(
        sel: Selection,
        parent: Any,
        accessors: ObjectAccess,
        path: List[PathSegment]
    ): (String, Json, Boolean) = sel match {
      case TypeNameField(key, static)                  =>
        (key, Json.fromString(if (accessors == null) static else accessors.typeName), false)
      case InlineField(key, field, selections, tpe, _) =>
        val at             = path :+ PathSegment.Field(key)
        val (json, bubble) = accessors.fields(field) match {
          case FieldAccess.Leaf(get)      => leaf(get(parent), tpe, at)
          case FieldAccess.Composite(get) =>
            Try(get(parent)) match {
              case Success(child) => value(selections, child, at, tpe)
              case Failure(_)     => unwritable(tpe, at)
            }
        }
        (key, json, bubble)
      case NodeField(key, _, id, tpe, _)               =>
        val at             = path :+ PathSegment.Field(key)
        val raw            = results.get(id).flatMap(_.values.collectFirst { case (`at`, v) => v }).orNull
        val node           = plan.node(id).get
        val (json, bubble) =
          // the encoder of a leaf is for the type that the resolver returns, so it gets the value as the resolver
          // gave it: an `Option` stays an `Option`
          if (node.selectionSet.isEmpty) leaf(if (raw == null) Json.Null else leaves(node.field)(raw), tpe, at)
          else value(node.selectionSet, raw, at, tpe)
        (key, json, bubble)
    }

    def value(selectionSet: SelectionSet, raw: Any, path: List[PathSegment], tpe: TypeRef): (Json, Boolean) = {
      val nonNull = tpe.isNonNull
      val core    = tpe match { case TypeRef.NonNull(inner) => inner; case other => other }
      (present(raw), core) match {
        case (null, _)                                     =>
          if (nonNull) { noteNull(path); (Json.Null, true) }
          else (Json.Null, false)
        case (items: Iterable[?], TypeRef.ListOf(element)) =>
          val assembled = items.toList.zipWithIndex.map { case (item, index) =>
            value(selectionSet, item, path :+ PathSegment.Index(index), element)
          }
          if (assembled.exists(_._2)) (Json.Null, nonNull) else (Json.fromValues(assembled.map(_._1)), false)
        case (obj, _)                                      =>
          // a value of a class that no member of the type has, such as a subclass of one
          Try(access(tpe.named, obj)) match {
            case Failure(_)         => unwritable(tpe, path)
            case Success(accessors) =>
              val fields =
                selectionSet.selections
                  .filter(s => applies(s.appliesTo, accessors.typeName))
                  .map(selection(_, obj, accessors, path))
              if (fields.exists(_._3)) (Json.Null, nonNull) else (Json.obj(fields.map(f => f._1 -> f._2)*), false)
          }
      }
    }

    val roots = plan.roots.selections.map(selection(_, null, null, Nil))
    val data  = if (roots.exists(_._3)) Json.Null else Json.obj(roots.map(r => r._1 -> r._2)*)
    Response(data, Chain.fromSeq(results.values.toList.flatMap(_.errors.toList)) ++ Chain.fromSeq(nulls.result()))
  }
}

private[torpor] object Executor {

  /** What the client reads for a failure that the application did not map. */
  val internalError: HookError = HookError("internal error", FieldError.UpstreamUnavailable)
}
