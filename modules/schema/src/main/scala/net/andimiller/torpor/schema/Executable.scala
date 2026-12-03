package net.andimiller.torpor.schema

import cats.data.NonEmptyChain
import net.andimiller.torpor.core.{Response, Value}

/** Torpor's own executable document AST, plus the front door: parse, validate, select one operation.
  *
  * The AST is deliberately plain. Fragment expansion, alias handling and selection normalisation belong to the planner
  * (M0 step 3); this layer only guarantees the document is well-formed and provably safe to plan.
  */
enum OperationKind(val label: String) {
  case Query extends OperationKind("query")
  case Mutation extends OperationKind("mutation")
  case Subscription extends OperationKind("subscription")
}

sealed trait Selection {
  def directives: List[Directive]
  def origin: Origin
}

final case class Argument(name: String, value: Value, origin: Origin)

final case class Directive(name: String, args: List[Argument], origin: Origin)

final case class FieldSelection(
    alias: Option[String],
    name: String,
    args: List[Argument],
    directives: List[Directive],
    selections: List[Selection],
    origin: Origin
) extends Selection {
  def responseKey: String = alias.getOrElse(name)
}

final case class FragmentSpread(name: String, directives: List[Directive], origin: Origin) extends Selection

final case class InlineFragment(
    typeCondition: Option[String],
    directives: List[Directive],
    selections: List[Selection],
    origin: Origin
) extends Selection

final case class VariableDefinition(name: String, tpe: TypeRef, default: Option[Value], origin: Origin)

final case class OperationDefinition(
    kind: OperationKind,
    name: Option[String],
    variables: List[VariableDefinition],
    directives: List[Directive],
    selections: List[Selection],
    origin: Origin
)

final case class FragmentDefinition(
    name: String,
    typeCondition: String,
    directives: List[Directive],
    selections: List[Selection],
    origin: Origin
)

final case class ExecutableDocument(operations: List[OperationDefinition], fragments: List[FragmentDefinition]) {
  def fragment(name: String): Option[FragmentDefinition] = fragments.find(_.name == name)
}

/** A validated document plus the operation the caller asked for. The planner needs the fragments for expansion, which
  * is why it takes this rather than a bare `OperationDefinition`.
  */
final case class Validated(document: ExecutableDocument, operation: OperationDefinition)(
    private[torpor] val parsed: ParsedQuery
)

/** The document as the parser gave it. Sangria reads it again for introspection and for the arguments. */
final private[torpor] class ParsedQuery(val document: sangria.ast.Document)

object Executable {

  /** Parse and validate `query` against `schema`, then select the operation to run.
    *
    * The whole document is validated, per the spec; `operationName` only chooses which operation the caller gets.
    */
  def validate(
      schema: Schema,
      query: String,
      operationName: Option[String] = None,
      source: String = "query"
  ): Either[NonEmptyChain[ValidationError], Validated] =
    for {
      parsed   <- SangriaBridge.parseQuery(source, query)
      document <- check(schema, parsed, source)
      selected <- select(document, operationName, source)
    } yield Validated(document, selected)(new ParsedQuery(parsed))

  /** The text of a validated document, with `__typename` in each selection set of a union or an interface. A client
    * reads `__typename` to know which member of the union or the interface each value is.
    */
  def withTypenames(schema: Schema, validated: Validated): String =
    schema.sangria.withTypenames(validated.parsed.document)

  /** Parse and validate without selecting an operation. Used by the conformance suite. */
  def parse(
      schema: Schema,
      query: String,
      source: String = "query"
  ): Either[NonEmptyChain[ValidationError], ExecutableDocument] =
    SangriaBridge.parseQuery(source, query).flatMap(check(schema, _, source))

  /** The answer to an operation that selects introspection fields only, and `None` for each other operation. The schema
    * answers it: there is no plan, and no resolver runs. `Left` has why a variable does not fit.
    */
  def introspection(
      schema: Schema,
      validated: Validated,
      variables: Map[String, Value] = Map.empty
  ): Option[Either[List[String], () => Response]] = {
    val roots = rootFields(validated.document, validated.operation.selections)
    Option.when(roots.nonEmpty && roots.forall(_.name.startsWith("__")))(
      schema.sangria.introspect(validated.parsed.document, validated.operation.name, variables)
    )
  }

  /** Sangria applies the validation rules of the specification. Torpor then refuses what it does not run. */
  private def check(
      schema: Schema,
      parsed: sangria.ast.Document,
      source: String
  ): Either[NonEmptyChain[ValidationError], ExecutableDocument] =
    NonEmptyChain.fromSeq(schema.sangria.validate(source, parsed)) match {
      case Some(errors) => Left(errors)
      case None         =>
        SangriaBridge.translateExecutable(source, parsed).flatMap { document =>
          NonEmptyChain.fromSeq(document.operations.flatMap(policy(schema, document, _))).toLeft(document)
        }
    }

  private def policy(
      schema: Schema,
      document: ExecutableDocument,
      operation: OperationDefinition
  ): List[ValidationError] = {
    val root = operation.kind match {
      case OperationKind.Query        => schema.query
      case OperationKind.Mutation     => schema.mutation
      case OperationKind.Subscription => schema.subscription
    }
    if (operation.kind == OperationKind.Subscription)
      List(ValidationError(ValidationError.Unsupported, "subscriptions are not implemented yet", operation.origin))
    else if (root.isEmpty)
      List(
        ValidationError(
          ValidationError.OperationType,
          s"the schema has no ${operation.kind.label} root type",
          operation.origin
        )
      )
    else {
      val roots = rootFields(document, operation.selections)
      val mixed = roots.exists(!_.name.startsWith("__"))
      roots.collect {
        case field if mixed && (field.name == "__schema" || field.name == "__type") =>
          ValidationError(
            ValidationError.Unsupported,
            s"introspection field '${field.name}' cannot be selected with fields that a source resolves",
            field.origin
          )
      }
    }
  }

  /** The fields of a selection set, with each fragment expanded. */
  private def rootFields(document: ExecutableDocument, selections: List[Selection]): List[FieldSelection] = {
    def go(current: List[Selection], seen: Set[String]): List[FieldSelection] =
      current.flatMap {
        case field: FieldSelection                       => List(field)
        case inline: InlineFragment                      => go(inline.selections, seen)
        case spread: FragmentSpread if seen(spread.name) => Nil
        case spread: FragmentSpread                      =>
          document.fragment(spread.name).toList.flatMap(fragment => go(fragment.selections, seen + spread.name))
      }
    go(selections, Set.empty)
  }
  private def select(
      document: ExecutableDocument,
      operationName: Option[String],
      source: String
  ): Either[NonEmptyChain[ValidationError], OperationDefinition] =
    (operationName, document.operations) match {
      case (Some(name), ops) =>
        ops.find(_.name.contains(name)) match {
          case Some(op) => Right(op)
          case None     =>
            Left(
              error(
                ValidationError.OperationSelection,
                s"no operation named '$name' in the document",
                origin(document, source)
              )
            )
        }
      case (None, op :: Nil) => Right(op)
      case (None, Nil)       =>
        Left(error(ValidationError.OperationSelection, "the document contains no operations", Origin(source)))
      case (None, ops)       =>
        Left(
          error(
            ValidationError.OperationSelection,
            s"the document contains ${ops.size} operations, so an operationName is required",
            ops.head.origin
          )
        )
    }

  private def origin(document: ExecutableDocument, source: String): Origin =
    document.operations.headOption.map(_.origin).getOrElse(Origin(source))

  private def error(rule: String, detail: String, at: Origin): NonEmptyChain[ValidationError] =
    NonEmptyChain.one(ValidationError(rule, detail, at))
}
