package net.andimiller.torpor.schema

import io.circe.Json
import cats.data.Chain
import net.andimiller.torpor.core.{FieldError, PathSegment, Response, Value}
import sangria.ast
import sangria.execution.{ExceptionHandler, Executor, ValueCollector, VariableValue, WithViolations}
import sangria.marshalling.{InputUnmarshaller, MarshallerCapability}
import sangria.marshalling.queryAst.*
import sangria.renderer.{QueryRenderer, SchemaFilter, SchemaRenderer}
import sangria.schema.{
  AbstractType,
  DefaultAstSchemaBuilder,
  Type as SangriaType,
  EnumType,
  InputObjectType,
  InputType,
  ListInputType,
  ObjectLikeType,
  OptionInputType,
  Schema as Underlying
}
import sangria.validation.{AstNodeLocation, QueryValidator, Violation}

import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext}
import scala.util.control.NonFatal
import scala.util.{Failure, Success, Try}

/** The merged schema as Sangria holds it.
  *
  * Sangria has the type system, the validation rules of the specification, introspection and the SDL printer. Torpor
  * asks it, and has no second implementation of these. No public signature of Torpor has this type or a type of
  * Sangria.
  */
final private[torpor] class SangriaSchema private (underlying: Underlying[Any, Any]) {

  /** Every validation rule of the specification, as Sangria implements them. */
  def validate(source: String, document: ast.Document): List[ValidationError] =
    QueryValidator.default
      .validateQuery(underlying, document, Map.empty, None)
      .toList
      .map(SangriaSchema.error(source, _))
      .filterNot(SangriaSchema.isFalseSpread)

  /** The text of the document, with `__typename` in each selection set of a field whose type is a union or an
    * interface, where that selection set does not select it already.
    */
  def withTypenames(document: ast.Document): String = {
    def selectsTypename(selections: Vector[ast.Selection]): Boolean                                   = selections.exists {
      case field: ast.Field => field.alias.isEmpty && field.name == "__typename"
      case _                => false
    }
    def typename(selections: Vector[ast.Selection], tpe: Option[SangriaType]): Vector[ast.Selection]  = tpe match {
      case Some(_: AbstractType) if !selectsTypename(selections) =>
        selections :+ ast.Field(None, "__typename", Vector.empty, Vector.empty, Vector.empty)
      case _                                                     => selections
    }
    def within(selections: Vector[ast.Selection], parent: Option[SangriaType]): Vector[ast.Selection] =
      selections.map {
        case field: ast.Field if field.selections.nonEmpty =>
          val tpe = parent
            .collect { case objectLike: ObjectLikeType[?, ?] => objectLike }
            .flatMap(_.getField(underlying, field.name).headOption)
            .map(_.fieldType.namedType)
          field.copy(selections = typename(within(field.selections, tpe), tpe))
        case fragment: ast.InlineFragment                  =>
          val tpe =
            fragment.typeCondition.flatMap(condition => underlying.outputTypes.get(condition.name)).orElse(parent)
          fragment.copy(selections = within(fragment.selections, tpe))
        case other                                         => other
      }
    val definitions                                                                                   = document.definitions.map {
      case operation: ast.OperationDefinition =>
        val root: Option[SangriaType] = operation.operationType match {
          case ast.OperationType.Query        => Some(underlying.query)
          case ast.OperationType.Mutation     => underlying.mutation
          case ast.OperationType.Subscription => underlying.subscription
        }
        operation.copy(selections = within(operation.selections, root))
      case fragment: ast.FragmentDefinition   =>
        fragment.copy(selections = within(fragment.selections, underlying.outputTypes.get(fragment.typeCondition.name)))
      case other                              => other
    }
    QueryRenderer.renderPretty(document.copy(definitions = definitions))
  }

  /** The schema as one SDL document. */
  // Sangria has scalars of its own that the specification does not have, such as `Long` and `BigDecimal`. A fragment
  // that declares one declares a custom scalar, so its definition is in the document.
  lazy val render: String = SchemaRenderer.renderSchema(underlying, SchemaFilter.withoutGraphQLBuiltIn)

  /** The variables of one operation, coerced to the types that the operation declares. `Left` has why a value does not
    * fit.
    */
  def variables(
      document: ast.Document,
      operationName: Option[String],
      input: Map[String, Value]
  ): Either[List[String], SangriaSchema.Variables] = {
    val supplied: Value = Value.ObjectValue(input.toList)
    val collector       =
      new ValueCollector[Unit, Value](underlying, supplied, None, None, (), ExceptionHandler.empty, None, false)(
        using SangriaSchema.ClientValues
      )
    val declared        = document.operations.get(operationName).fold(Vector.empty)(_.variables)
    collector.getVariableValues(declared, None) match {
      case Success(values) => Right(new SangriaSchema.Variables(collector, values))
      case Failure(error)  => Left(SangriaSchema.reasons(error))
    }
  }

  /** The arguments of one field, as the specification coerces them: each variable has its value, each default is filled
    * in, and each value has the type that the SDL declares. An argument that the query leaves out, and that has no
    * default, is not in the result.
    */
  def arguments(
      parentType: String,
      field: String,
      written: List[(String, Value)],
      variables: SangriaSchema.Variables
  ): Either[List[String], List[(String, Value)]] =
    underlying.allTypes.get(parentType) match {
      case Some(parent: ObjectLikeType[?, ?]) =>
        parent.fieldsByName.get(field).flatMap(_.headOption) match {
          case Some(definition) => coerce(definition.arguments, written, variables)
          case None             => Right(Nil)
        }
      case _                                  => Right(Nil)
    }

  /** The arguments of one directive in a query, such as the `if` of `@skip`. */
  def directive(
      name: String,
      written: List[(String, Value)],
      variables: SangriaSchema.Variables
  ): Either[List[String], List[(String, Value)]] =
    underlying.directivesByName.get(name) match {
      case Some(definition) => coerce(definition.arguments, written, variables)
      case None             => Right(Nil)
    }

  private def coerce(
      definitions: List[sangria.schema.Argument[?]],
      written: List[(String, Value)],
      variables: SangriaSchema.Variables
  ): Either[List[String], List[(String, Value)]] = {
    val nodes = written.toVector.map((name, value) => ast.Argument(name, SangriaSchema.toAst(value)))
    variables.collector.getArgumentValues(None, definitions, nodes, variables.values) match {
      case Failure(error) => Left(SangriaSchema.reasons(error))
      case Success(args)  =>
        Right(
          definitions
            .filter(definition => args.argsWithDefault(definition.name) || !args.undefinedArgs(definition.name))
            .flatMap(definition =>
              args.raw
                .get(definition.name)
                .orElse(args.defaultInfo.get(definition.name))
                .map(raw => definition.name -> SangriaSchema.toValue(raw, definition.argumentType))
            )
            .sortBy(_._1)
        )
    }
  }

  /** The answer to a document that selects introspection fields only. No resolver of a source runs: the schema that
    * Sangria built from the SDL answers each field, on the calling thread.
    *
    * `Left` has why a variable does not fit, as for each other request. The answer has the errors that Sangria gives
    * while it runs, and it does not throw.
    */
  def introspect(
      document: ast.Document,
      operationName: Option[String],
      variables: Map[String, Value]
  ): Either[List[String], () => Response] =
    this.variables(document, operationName, variables).map { _ => () =>
      given ExecutionContext         = ExecutionContext.parasitic
      given InputUnmarshaller[Value] = SangriaSchema.ClientValues
      val input: Value               = Value.ObjectValue(variables.toList)
      Try(
        Await.result(
          Executor.execute(underlying, document, operationName = operationName, variables = input),
          Duration.Inf
        )
      ) match {
        case Success(result) =>
          val json = SangriaSchema.toJson(result).hcursor
          Response(json.downField("data").focus.getOrElse(Json.Null), SangriaSchema.errors(json.downField("errors")))
        case Failure(error)  =>
          Response(
            Json.Null,
            Chain.fromSeq(SangriaSchema.reasons(error).map(FieldError(_, Nil, FieldError.InvalidInput)))
          )
      }
    }
}

private[torpor] object SangriaSchema {

  /** The coerced variables of one operation. Only this file reads it. */
  final class Variables private[SangriaSchema] (
      private[SangriaSchema] val collector: ValueCollector[Unit, Value],
      private[SangriaSchema] val values: Map[String, VariableValue]
  )

  /** How Sangria reads the variables of a request. They come from JSON, so a string can be the name of an enum value:
    * JSON has no other way to write one. A literal in the query does not get this, and Sangria reads it as GraphQL.
    */
  private[SangriaSchema] object ClientValues extends InputUnmarshaller[Value] {
    def getRootMapValue(node: Value, key: String): Option[Value] = getMapValue(node, key)
    def isMapNode(node: Value): Boolean                          = node.isInstanceOf[Value.ObjectValue]
    def getMapValue(node: Value, key: String): Option[Value]     = node match {
      case Value.ObjectValue(fields) => fields.collectFirst { case (`key`, value) => value }
      case _                         => None
    }
    def getMapKeys(node: Value): Iterable[String]                = node match {
      case Value.ObjectValue(fields) => fields.map(_._1)
      case _                         => Nil
    }
    def isListNode(node: Value): Boolean                         = node.isInstanceOf[Value.ListValue]
    def getListValue(node: Value): Seq[Value]                    = node match {
      case Value.ListValue(values) => values
      case _                       => Nil
    }
    def isDefined(node: Value): Boolean                          = node != Value.NullValue
    def isEnumNode(node: Value): Boolean                         = node match {
      case _: Value.StringValue | _: Value.EnumValue => true
      case _                                         => false
    }
    def isScalarNode(node: Value): Boolean                       = node match {
      case _: Value.IntValue | _: Value.FloatValue | _: Value.StringValue | _: Value.BooleanValue |
          _: Value.EnumValue =>
        true
      case _ => false
    }
    def isVariableNode(node: Value): Boolean                     = false
    def getVariableName(node: Value): String                     =
      throw new IllegalArgumentException("the value of a variable is not a variable")
    def getScalarValue(node: Value): Any                         = getScalaScalarValue(node)
    def getScalaScalarValue(node: Value): Any                    = node match {
      case Value.IntValue(value) if value.isValidInt => value.toInt
      case Value.IntValue(value)                     => value
      case Value.FloatValue(value)                   => value
      case Value.StringValue(value)                  => value
      case Value.BooleanValue(value)                 => value
      case Value.EnumValue(value)                    => value
      case other                                     => other
    }
    def render(node: Value): String                              = node.toJson.noSpaces
  }

  /** The errors of a result of Sangria, as the errors of a response. */
  private def errors(cursor: io.circe.ACursor): Chain[FieldError] =
    Chain.fromSeq(cursor.values.toList.flatten.map { error =>
      val path = error.hcursor.downField("path").values.toList.flatten.flatMap { segment =>
        segment.asNumber.flatMap(_.toInt).map(PathSegment.Index(_)).orElse(segment.asString.map(PathSegment.Field(_)))
      }
      FieldError(
        message = error.hcursor.get[String]("message").getOrElse("introspection failed"),
        path = path,
        code = FieldError.InvalidInput
      )
    })

  private def reasons(error: Throwable): List[String] = error match {
    case violations: WithViolations =>
      violations.violations.toList.map {
        case located: AstNodeLocation => located.simpleErrorMessage
        case other                    => other.errorMessage
      }
    case other                      => List(Option(other.getMessage).getOrElse(other.toString))
  }

  /** A value that Sangria coerced, as a Torpor value. Sangria holds a nullable value as an `Option`, an input object as
    * a map and an enum value as its name. A literal of a custom scalar comes back as it was written.
    */
  private def toValue(raw: Any, tpe: InputType[?]): Value = raw match {
    case None | null        => Value.NullValue
    case Some(inner)        => toValue(inner, tpe)
    case literal: ast.Value => SangriaBridge.toValue(literal)
    case _                  =>
      (tpe, raw) match {
        case (OptionInputType(of), _)                                                  => toValue(raw, of)
        case (ListInputType(of), items: Iterable[?])                                   => Value.ListValue(items.toList.map(toValue(_, of)))
        case (_: EnumType[?], _)                                                       => Value.EnumValue(raw.toString)
        case (obj: InputObjectType[?], fields: collection.Map[String, Any] @unchecked) =>
          Value.ObjectValue(
            obj.fields.flatMap(field =>
              fields.get(field.name).map(value => field.name -> toValue(value, field.fieldType))
            )
          )
        case _                                                                         => plain(raw)
      }
  }

  private def plain(raw: Any): Value = raw match {
    case None | null                             => Value.NullValue
    case Some(inner)                             => plain(inner)
    case literal: ast.Value                      => SangriaBridge.toValue(literal)
    case value: Value                            => value
    case value: Boolean                          => Value.BooleanValue(value)
    case value: Int                              => Value.IntValue(BigInt(value))
    case value: Long                             => Value.IntValue(BigInt(value))
    case value: BigInt                           => Value.IntValue(value)
    case value: Float                            => Value.FloatValue(BigDecimal(value.toDouble))
    case value: Double                           => Value.FloatValue(BigDecimal(value))
    case value: BigDecimal                       => Value.FloatValue(value)
    case fields: collection.Map[?, ?] @unchecked =>
      Value.ObjectValue(fields.toList.map((k, v) => k.toString -> plain(v)))
    case items: Iterable[?]                      => Value.ListValue(items.toList.map(plain))
    case other                                   => Value.StringValue(other.toString)
  }

  /** Builds the schema from the documents of the fragments. `roots` are the root types that a fragment can extend with
    * no definition: the first extension of each becomes its definition. `Left` has what Sangria rejects.
    */
  def build(documents: List[ast.Document], roots: Set[String]): Either[List[String], SangriaSchema] =
    try Right(new SangriaSchema(Underlying.buildFromAst(merged(documents, roots), Builder)))
    catch {
      case e: sangria.schema.SchemaValidationException => Left(e.violations.toList.map(_.errorMessage).distinct)
      case NonFatal(e)                                 => Left(List(Option(e.getMessage).getOrElse(e.toString)))
    }

  private def merged(documents: List[ast.Document], roots: Set[String]): ast.Document = {
    val definitions = documents.flatMap(_.definitions)
    val defined     = definitions.collect { case d: ast.TypeDefinition => d.name }.toSet
    var missing     = roots -- defined
    val withRoots   = definitions.map {
      case e: ast.ObjectTypeExtensionDefinition if missing(e.name) =>
        missing -= e.name
        ast.ObjectTypeDefinition(
          name = e.name,
          interfaces = e.interfaces,
          fields = e.fields,
          directives = e.directives,
          description = None,
          comments = e.comments,
          trailingComments = e.trailingComments,
          location = e.location
        )
      case other                                                   => other
    }
    // several fragments can each declare the roots; `Schema.merge` has checked that they agree
    val schemas     = withRoots.collect { case d: ast.SchemaDefinition => d }
    val oneSchema   = schemas.headOption.map(first =>
      first.copy(operationTypes = schemas.flatMap(_.operationTypes).distinctBy(_.operation).toVector)
    )
    ast.Document((oneSchema.toList ++ withRoots.filterNot(_.isInstanceOf[ast.SchemaDefinition])).toVector)
  }

  /** The adapter for custom scalars. Sangria has no code for a scalar that only the SDL declares, so it refuses each
    * value of one. With this builder it lets each value through as it is: the source that declares the scalar reads it,
    * with the `Binding` of the scalar.
    */
  private object Builder extends DefaultAstSchemaBuilder[Any] {
    override def scalarCoerceUserInput(definition: ast.ScalarTypeDefinition): Any => Either[Violation, Any]        =
      value => Right(value)
    override def scalarCoerceInput(definition: ast.ScalarTypeDefinition): ast.Value => Either[Violation, Any]      =
      value => Right(value)
    override def scalarCoerceOutput(definition: ast.ScalarTypeDefinition): (Any, Set[MarshallerCapability]) => Any =
      (value, _) => value
  }

  /** Sangria refuses `{ dog { ... { name } } }` when `dog` is nullable: it says that a `Dog` can never be a `Dog`. For
    * a field that is a list it says that a `Dog` can never be a `[Dog!]`. An inline fragment with no type condition has
    * the type of its parent, so the specification always permits it.
    */
  private val sameType = """type '([^']+)' can never be of type '\[*\1[\]!]*'""".r

  private def isFalseSpread(error: ValidationError): Boolean =
    error.rule == "TypeIncompatibleAnonSpread" && sameType.findFirstIn(error.detail).isDefined

  private def error(source: String, violation: Violation): ValidationError = {
    val rule = violation.getClass.getSimpleName.stripSuffix("Violation")
    violation match {
      case located: AstNodeLocation =>
        val origin =
          located.locations.headOption.fold(Origin(source))(at => Origin(source, Some(at.line), Some(at.column)))
        ValidationError(rule, located.simpleErrorMessage, origin)
      case other                    => ValidationError(rule, other.errorMessage, Origin(source))
    }
  }

  private def toAst(value: Value): ast.Value = value match {
    case Value.IntValue(value)     => ast.BigIntValue(value)
    case Value.FloatValue(value)   => ast.BigDecimalValue(value)
    case Value.StringValue(value)  => ast.StringValue(value)
    case Value.BooleanValue(value) => ast.BooleanValue(value)
    case Value.EnumValue(value)    => ast.EnumValue(value)
    case Value.NullValue           => ast.NullValue()
    case Value.ListValue(values)   => ast.ListValue(values.toVector.map(toAst))
    case Value.ObjectValue(fields) =>
      ast.ObjectValue(fields.toVector.map((name, value) => ast.ObjectField(name, toAst(value))))
    case Value.VariableValue(name) => ast.VariableValue(name)
  }

  private def toJson(value: ast.Value): Json = value match {
    case v: ast.IntValue        => Json.fromInt(v.value)
    case v: ast.BigIntValue     => Json.fromBigInt(v.value)
    case v: ast.FloatValue      => Json.fromDoubleOrNull(v.value)
    case v: ast.BigDecimalValue => Json.fromBigDecimal(v.value)
    case v: ast.StringValue     => Json.fromString(v.value)
    case v: ast.BooleanValue    => Json.fromBoolean(v.value)
    case v: ast.EnumValue       => Json.fromString(v.value)
    case v: ast.ListValue       => Json.fromValues(v.values.map(toJson))
    case v: ast.ObjectValue     => Json.obj(v.fields.map(field => field.name -> toJson(field.value))*)
    case _: ast.NullValue       => Json.Null
    case _: ast.VariableValue   => Json.Null
  }
}
