package net.andimiller.torpor.source

import cats.data.NonEmptyChain
// core's Argument/Value are the plan's; schema's wildcard supplies the query AST, whose `Selection` and
// `QueryArgument` are distinct types. Named imports win over the wildcard.
import net.andimiller.torpor.core.{
  Argument,
  FieldCoordinate,
  InlineField,
  NodeField,
  NodeId,
  Plan,
  PlanNode,
  SelectionSet,
  TypeNameField,
  TypeRef,
  Value
}
import net.andimiller.torpor.schema.*
import net.andimiller.torpor.schema.Argument as QueryArgument

enum PlanErrorKind(val label: String) {
  case MissingRoot extends PlanErrorKind("missing root type")
  case InvalidField extends PlanErrorKind("invalid field")
  case MergeConflict extends PlanErrorKind("merge conflict")
  case InvalidValue extends PlanErrorKind("invalid value")
  case LimitExceeded extends PlanErrorKind("limit exceeded")
  case Unsupported extends PlanErrorKind("unsupported")
}

final case class PlanError(kind: PlanErrorKind, detail: String, origin: Origin) {
  def render: String = s"${origin.render}: ${kind.label}: $detail"
}

/** Query + merged schema → plan. Pure: no effects, no resolvers, no I/O.
  *
  * Field ownership comes from the merged schema: a field declared by an `extend type` needs its own batch call, so it
  * becomes a node; a field declared in the type definition is already on the value the parent node produced, so it is
  * read inline. Root fields always become nodes, because there is no parent value to read them from.
  *
  * Everything the plan holds is serialisable data: string ids, literal argument values (variables substituted here, SDL
  * defaults filled and values coerced), and selection sets. The snapshot will contain it.
  */
object Planner {

  def build(
      schema: Schema,
      validated: Validated,
      variables: Map[String, Value] = Map.empty,
      limits: Limits = Limits.none
  ): Either[NonEmptyChain[PlanError], Plan] =
    new Builder(schema, validated, variables, limits, Map.empty).run()

  /** The plan of a server: the readers of its sources read the arguments of each node. */
  private[torpor] def buildWith(
      schema: Schema,
      validated: Validated,
      variables: Map[String, Value],
      limits: Limits,
      readers: Readers
  ): Either[NonEmptyChain[PlanError], Plan] =
    new Builder(schema, validated, variables, limits, readers).run()

  /** How to read the arguments of a field as the value that its resolver takes, by source and coordinate. The readers
    * of a server come from the fragments of its sources, which also give the type that each resolver takes. With no
    * reader, a node has its literal arguments only.
    */
  private[torpor] type Readers = Map[(String, FieldCoordinate), List[Argument] => Either[String, Any]]

  /** The arguments of each node of `plan` that has none yet, read from the literal arguments of the node. A plan from a
    * snapshot needs this. `Left` has each node whose arguments its reader refuses.
    */
  private[torpor] def readArguments(plan: Plan, readers: Readers): Either[NonEmptyChain[String], Plan] = {
    val read = plan.nodes.filterNot(node => plan.arguments.contains(node.id)).flatMap { node =>
      readers.get(node.source -> node.field).map { reader =>
        reader(node.args).left.map(why => s"${node.field.render}: $why").map(node.id -> _)
      }
    }
    NonEmptyChain.fromSeq(read.collect { case Left(why) => why }) match {
      case Some(refused) => Left(refused)
      case None          => Right(plan.withArguments(plan.arguments ++ read.collect { case Right(entry) => entry }))
    }
  }

  private val builtinScalars = Set("Int", "Float", "String", "Boolean", "ID")

  /** Checked on the plan, not on the query text: the plan is what will actually run. */
  final case class Limits(maxDepth: Int = Int.MaxValue, maxFields: Int = Int.MaxValue)

  object Limits {
    val none: Limits = Limits()
  }

  private final class Builder(
      schema: Schema,
      validated: Validated,
      variables: Map[String, Value],
      limits: Limits,
      readers: Readers
  ) {
    import validated.{document, operation}

    private var nodes   = List.empty[PlanNode]
    private var decoded = Map.empty[NodeId, Any]
    private var counter = 0
    // how many fields are planned, and if that is over the limit. The planner stops there: a field that is planned
    // once per implementer can make a large plan from a small query.
    private var planned = 0
    private var tooMany = false
    private val errors  = Vector.newBuilder[PlanError]

    def run(): Either[NonEmptyChain[PlanError], Plan] = {
      val rootName = operation.kind match {
        case OperationKind.Query        => schema.query
        case OperationKind.Mutation     => schema.mutation
        case OperationKind.Subscription => schema.subscription
      }

      val (rootTypeName, roots) = rootName.flatMap(schema.types.get) match {
        case None       =>
          error(PlanErrorKind.MissingRoot, s"the schema has no ${operation.kind.label} root type", operation.origin)
          ("", SelectionSet.empty)
        case Some(root) =>
          val fields = coalesce(expand(root, operation.selections, Nil))
          (root.name, planSelectionSet(root, fields, level = 1, parentNode = None, atRoot = true))
      }

      val plan = Plan(rootTypeName, roots, nodes.sortBy(node => idOrder(node.id)).toList)(decoded)

      if (plan.depth > limits.maxDepth) {
        error(
          PlanErrorKind.LimitExceeded,
          s"query depth ${plan.depth} exceeds maxDepth ${limits.maxDepth}",
          operation.origin
        )
      }
      if (tooMany || plan.fieldCount > limits.maxFields) {
        error(
          PlanErrorKind.LimitExceeded,
          s"query has more than ${limits.maxFields} fields, which exceeds maxFields ${limits.maxFields}",
          operation.origin
        )
      }

      NonEmptyChain.fromSeq(errors.result()) match {
        case Some(problems) => Left(problems)
        case None           => Right(plan)
      }
    }

    private def error(kind: PlanErrorKind, detail: String, at: Origin): Unit =
      errors += PlanError(kind, detail, at)

    /** A field after fragments are expanded and directives applied, still holding raw child selections. `definition` is
      * resolved against the type named by `condition`, which is the innermost fragment's type condition.
      */
    private final case class RawField(
        responseKey: String,
        name: String,
        args: List[QueryArgument],
        selections: List[Selection],
        origin: Origin,
        definition: FieldDef,
        condition: String,
        applies: List[String]
    )

    private def nextId(): NodeId = {
      val id = NodeId(s"n$counter")
      counter += 1
      id
    }

    private def idOrder(id: NodeId): Long =
      id.value.drop(1).toLongOption.getOrElse(0L)

    /** Expand fragments, evaluate `@skip`/`@include`, then merge selections that share a response key. This is the
      * normalisation the notes insist on: batching keys are selection sets, so two textually different selections that
      * collect to the same fields must produce the same set.
      *
      * `inherited` is the set of concrete types the enclosing fragments restrict the selection to; empty means every
      * type the parent can be. A fragment on a union member or interface adds its own restriction.
      */
    private def expand(parent: TypeDef, selections: List[Selection], inherited: List[String]): List[RawField] = {
      val collected = List.newBuilder[RawField]

      selections.foreach {
        case field: FieldSelection =>
          if (included(field.directives)) {
            fieldDefinition(parent, field.name, field.origin).foreach { definition =>
              // An implementer may serve an interface's field with a resolver, which the interface's own definition
              // cannot say. So the field is planned once per type the value can be, as `... on T { field }` would be.
              val implementers                                      =
                if (parent.kind == TypeKind.InterfaceType && field.name != "__typename")
                  (if (inherited.nonEmpty) inherited else possibleTypes(parent.name)).flatMap(schema.types.get)
                else Nil
              val served                                            = implementers.flatMap { implementer =>
                fieldDefinition(implementer, field.name, field.origin).map(implementer -> _)
              }
              // Where each implementer holds the field in its value, with the type that the interface declares, one
              // plan of the field is right for each of them. So a query does not grow by the number of implementers,
              // in its count of fields or in the size of its plan.
              val asDeclared                                        = !definition.fromExtension &&
                served.forall { case (_, own) => !own.fromExtension && own.tpe == definition.tpe }

              // each definition the field is planned with, the type whose resolver serves it, and the types it
              // applies to
              val plannedAs: List[(FieldDef, String, List[String])] =
                if (implementers.isEmpty || asDeclared) List((definition, servedOn(definition, parent.name), inherited))
                else
                  served.map { case (implementer, own) =>
                    (own, servedOn(own, implementer.name), List(implementer.name))
                  }

              plannedAs.foreach { case (served, condition, applies) =>
                collected += RawField(
                  responseKey = field.responseKey,
                  name = field.name,
                  args = field.args,
                  selections = field.selections,
                  origin = field.origin,
                  definition = served,
                  condition = condition,
                  applies = applies
                )
              }
            }
          }

        case spread: FragmentSpread =>
          if (included(spread.directives)) {
            document.fragment(spread.name) match {
              case None           =>
                error(PlanErrorKind.InvalidField, s"fragment '${spread.name}' is not defined", spread.origin)
              case Some(fragment) =>
                fragmentType(fragment.typeCondition, parent, inherited, spread.origin).foreach {
                  case (condition, applies) =>
                    collected ++= expand(condition, fragment.selections, applies)
                }
            }
          }

        case inline: InlineFragment =>
          if (included(inline.directives)) {
            inline.typeCondition match {
              case None            =>
                collected ++= expand(parent, inline.selections, inherited)
              case Some(condition) =>
                fragmentType(condition, parent, inherited, inline.origin).foreach { case (tpe, applies) =>
                  collected ++= expand(tpe, inline.selections, applies)
                }
            }
          }
      }

      merge(parent, inherited, collected.result())
    }

    /** The type whose resolver serves a field of `typeName`: the interface named by `servedBy`, for a field that the
      * type and its interface both add, which one resolver serves. Every other field is served, or read, on the type.
      */
    private def servedOn(definition: FieldDef, typeName: String): String =
      if (definition.fromExtension) definition.servedBy.getOrElse(typeName) else typeName

    /** One field for the implementers that one interface resolver serves alike. Planning an interface's field gives one
      * field for each implementer, which `merge` keeps apart so that a fragment on one implementer only adds to that
      * one. Once a selection set is expanded and merged, the implementers whose field is the same selection of the same
      * interface's resolver are one node, with one batch for all of their parents. It runs on a whole selection set
      * only, and never inside a fragment, since `merge` narrows a field to the types that two selections share.
      */
    private def coalesce(fields: List[RawField]): List[RawField] = {
      def servedNode(field: RawField): Boolean =
        field.definition.fromExtension && field.definition.servedBy.contains(field.condition) &&
          field.applies.nonEmpty
      def shape(field: RawField)               =
        (field.responseKey, field.name, field.condition, arguments(field), field.selections)
      fields.foldLeft(List.empty[RawField]) { (acc, field) =>
        if (!servedNode(field)) acc :+ field
        else
          acc.indexWhere(other => servedNode(other) && shape(other) == shape(field)) match {
            case -1 => acc :+ field
            case at => acc.updated(at, acc(at).copy(applies = (acc(at).applies ++ field.applies).distinct))
          }
      }
    }

    /** The type a fragment's selections apply to, and the concrete types they are restricted to.
      *
      * `possibleTypes` are the object types a composite type can be at runtime: itself for an object, its members for a
      * union, its implementers for an interface. A fragment is valid when that set overlaps what the parent can be.
      */
    private def fragmentType(
        conditionName: String,
        parent: TypeDef,
        inherited: List[String],
        at: Origin
    ): Option[(TypeDef, List[String])] =
      schema.types.get(conditionName).filter(isComposite) match {
        case None            =>
          error(
            PlanErrorKind.InvalidField,
            s"fragment has type condition '$conditionName', which is not a composite type in the schema",
            at
          )
          None
        case Some(condition) =>
          val parentPossible = if (inherited.nonEmpty) inherited else possibleTypes(parent.name)
          val overlap        = possibleTypes(conditionName).filter(parentPossible.contains)
          // No value at this place can be of the type of the fragment, because a fragment around it has fewer types.
          // The fragment adds nothing. Validation has refused a fragment that the type of the parent cannot be.
          if (overlap.isEmpty) None
          else if (condition.name == parent.name) Some((condition, inherited))
          else Some((condition, overlap.sorted))
      }

    /** Object types a composite type can be at runtime. */
    private def possibleTypes(name: String): List[String] =
      schema.types.get(name) match {
        case Some(tpe) if tpe.kind == TypeKind.ObjectType    =>
          List(tpe.name)
        case Some(tpe) if tpe.kind == TypeKind.UnionType     =>
          tpe.unionMembers
        case Some(tpe) if tpe.kind == TypeKind.InterfaceType =>
          schema.types.values.toList
            .filter(possible => possible.kind == TypeKind.ObjectType && possible.interfaces.contains(tpe.name))
            .map(_.name)
            .sorted
        case _                                               => Nil
      }

    private def isComposite(tpe: TypeDef): Boolean =
      tpe.kind == TypeKind.ObjectType || tpe.kind == TypeKind.InterfaceType || tpe.kind == TypeKind.UnionType

    /** Gives each response key one selection for each set of types that get the same fields for it.
      *
      * A key can be selected more than one time, in fragments on different types: `{ id ... on Cat { id } }`. Each
      * object type that the parent can be gets the selections that apply to it, in the order of the query. The types
      * that get the same selections share one field, so a field with no fragment stays one field for all types.
      */
    private def merge(parent: TypeDef, inherited: List[String], fields: List[RawField]): List[RawField] = {
      val universe                               = if (inherited.nonEmpty) inherited else possibleTypes(parent.name)
      def typesOf(field: RawField): List[String] = if (field.applies.isEmpty) universe else field.applies

      val indexed = fields.zipWithIndex
      indexed.foreach { case (field, index) =>
        fields
          .take(index)
          .find { existing =>
            existing.responseKey == field.responseKey && applicable(existing.applies, field.applies) &&
            (existing.name != field.name || arguments(existing) != arguments(field))
          }
          .foreach { existing =>
            error(
              PlanErrorKind.MergeConflict,
              s"response key '${field.responseKey}' is used for '${existing.name}' and '${field.name}' with different arguments where their type conditions overlap (${existing.origin.render} and ${field.origin.render})",
              field.origin
            )
          }
      }

      indexed
        .groupBy { case (field, _) => field.responseKey }
        .values
        .toList
        .flatMap { sameKey =>
          // for each type, the selections that give it this key
          val byType = universe.map { tpe =>
            tpe -> sameKey.collect { case (field, index) if typesOf(field).contains(tpe) => index }.sorted
          }
          byType.filter(_._2.nonEmpty).groupMap(_._2)(_._1).toList.map { case (indexes, types) =>
            val parts = indexes.map(fields)
            val all   = types.size == universe.size
            indexes.head -> parts.head.copy(
              selections = parts.flatMap(_.selections),
              applies = if (all) inherited else types
            )
          }
        }
        .sortBy(_._1)
        .map(_._2)
    }

    /** Empty means "every type"; disjoint non-empty sets mean the two selections never apply to the same value. */
    private def applicable(first: List[String], second: List[String]): Boolean =
      first.isEmpty || second.isEmpty || first.exists(second.contains)

    private def arguments(field: RawField): List[(String, Value)] =
      field.args.sortBy(_.name).map(a => a.name -> a.value)

    private def planSelectionSet(
        parent: TypeDef,
        fields: List[RawField],
        level: Int,
        parentNode: Option[NodeId],
        atRoot: Boolean
    ): SelectionSet                                               = if (tooMany) SelectionSet.empty
    else {
      planned += fields.size
      tooMany = planned > limits.maxFields
      val selections = (if (tooMany) Nil else fields).flatMap { raw =>
        if (raw.name == "__typename") {
          Some(TypeNameField(raw.responseKey, raw.condition, raw.applies))
        } else {
          val definition             = raw.definition
          val childName              = definition.tpe.named
          val args                   = planArguments(raw)
          // The fragment of the source reads the arguments as the value that the resolver takes. A value that a
          // binding refuses is an error of the request, before any resolver runs.
          def read(id: NodeId): Unit =
            args.foreach { literal =>
              readers.get(definition.origin.source -> FieldCoordinate(raw.condition, raw.name)).foreach { reader =>
                reader(literal) match {
                  case Right(value) => decoded += id -> value
                  case Left(why)    =>
                    error(PlanErrorKind.InvalidValue, s"argument of '${raw.condition}.${raw.name}': $why", raw.origin)
                }
              }
            }

          if (isLeaf(childName)) {
            // a leaf added by `extend type` is served by its own resolver, exactly like a composite extension field
            if (atRoot || definition.fromExtension) {
              val id = nextId()
              read(id)
              nodes :+= PlanNode(
                id = id,
                source = definition.origin.source,
                field = FieldCoordinate(raw.condition, raw.name),
                args = args.getOrElse(Nil),
                selectionSet = SelectionSet.empty,
                dependencies = parentNode.toList,
                level = level
              )
              Some(NodeField(raw.responseKey, raw.name, id, definition.tpe, raw.applies))
            } else {
              Some(InlineField(raw.responseKey, raw.name, SelectionSet.empty, definition.tpe, raw.applies))
            }
          } else {
            schema.types.get(childName) match {
              case None        =>
                error(
                  PlanErrorKind.InvalidField,
                  s"field '${parent.name}.${raw.name}' has type '$childName', which is not defined",
                  raw.origin
                )
                None
              case Some(child) =>
                val expanded = coalesce(expand(child, raw.selections, Nil))
                if (!atRoot && !definition.fromExtension) {
                  val inner = planSelectionSet(child, expanded, level, parentNode, atRoot = false)
                  Some(InlineField(raw.responseKey, raw.name, inner, definition.tpe, raw.applies))
                } else {
                  // One node per selection site, so its arguments are the same for every parent in it. If node sharing
                  // across response keys ever lands, the arguments must join the node's identity.
                  val id    = nextId()
                  read(id)
                  val inner = planSelectionSet(child, expanded, level + 1, Some(id), atRoot = false)
                  nodes :+= PlanNode(
                    id = id,
                    source = definition.origin.source,
                    field = FieldCoordinate(raw.condition, raw.name),
                    args = args.getOrElse(Nil),
                    selectionSet = inner,
                    dependencies = parentNode.toList,
                    level = level
                  )
                  Some(NodeField(raw.responseKey, raw.name, id, definition.tpe, raw.applies))
                }
            }
          }
        }
      }

      SelectionSet(selections)
    }

    private def fieldDefinition(parent: TypeDef, name: String, at: Origin): Option[FieldDef] =
      if (name == "__typename") Some(FieldDef("__typename", TypeRef.NonNull(TypeRef.Named("String")), Nil, None, at))
      else if (parent.kind == TypeKind.UnionType) {
        error(PlanErrorKind.InvalidField, s"union '${parent.name}' has no field '$name'", at)
        None
      } else
        parent.fields.find(_.name == name) match {
          case None    =>
            error(PlanErrorKind.InvalidField, s"type '${parent.name}' has no field '$name'", at)
            None
          case Some(d) => Some(d)
        }

    private def included(directives: List[Directive]): Boolean =
      directives.forall { directive =>
        directive.name match {
          case "skip"    =>
            booleanArgument(directive) match {
              case Some(true) => false
              case _          => true
            }
          case "include" =>
            booleanArgument(directive) match {
              case Some(false) => false
              case _           => true
            }
          case _         => true
        }
      }

    private def booleanArgument(directive: Directive): Option[Boolean] =
      coerced.flatMap { variables =>
        val written = directive.args.map(argument => argument.name -> argument.value)
        schema.sangria.directive(directive.name, written, variables) match {
          case Left(reasons) =>
            reasons.foreach(error(PlanErrorKind.InvalidValue, _, directive.origin))
            None
          case Right(values) => values.collectFirst { case ("if", Value.BooleanValue(value)) => value }
        }
      }

    // ---- arguments --------------------------------------------------------------------------

    /** The variables of the operation, coerced one time. `None` when a value does not fit: the plan then has an error,
      * and no argument is read.
      */
    private lazy val coerced: Option[SangriaSchema.Variables] =
      schema.sangria.variables(validated.parsed.document, operation.name, variables) match {
        case Left(reasons) =>
          reasons.foreach(error(PlanErrorKind.InvalidValue, _, operation.origin))
          None
        case Right(values) => Some(values)
      }

    /** Sangria fills the SDL defaults, substitutes the variables and coerces each argument to its declared type. The
      * plan holds the result, so a bad client value is a request error and not a resolver failure. `None` when a value
      * does not fit: the plan then has an error.
      */
    private def planArguments(raw: RawField): Option[List[Argument]] =
      coerced.flatMap { variables =>
        val written = raw.args.map(argument => argument.name -> argument.value)
        schema.sangria.arguments(raw.condition, raw.name, written, variables) match {
          case Left(reasons) =>
            reasons.foreach(error(PlanErrorKind.InvalidValue, _, raw.origin))
            None
          case Right(values) => Some(values.map((name, value) => Argument(name, value)))
        }
      }

    private def isLeaf(name: String): Boolean =
      builtinScalars(name) || schema.types
        .get(name)
        .exists(t => t.kind == TypeKind.ScalarType || t.kind == TypeKind.EnumType)
  }
}
