package net.andimiller.torpor.conformance.differential

import cats.effect.IO
import io.circe.Json
import net.andimiller.torpor.core.Value
import sangria.ast
import sangria.execution.{ExceptionHandler, Executor, HandledException}
import sangria.marshalling.InputUnmarshaller
import sangria.marshalling.queryAst.*
import sangria.parser.QueryParser
import sangria.validation.QueryValidator
import sangria.schema.{Action, AnyFieldResolver, AstSchemaBuilder, Context, InstanceCheck, Schema}

import scala.concurrent.ExecutionContext

/** What the reference gave: the data, and the path of each error. */
final case class Answer(data: Json, errorPaths: List[String], messages: List[String] = Nil)

/** The gallery again, as a plain Sangria schema. Each field is answered for one parent at a time, with no batch and no
  * plan, so this is what the specification says a server gives. It shares no code with the executor of Torpor.
  */
object Reference {
  import Gallery.*

  private type Naive = (Any, Context[Unit, ?]) => Any

  /** The same rule as Torpor has: a key with no result is an error at the field. */
  private def required[V](found: Option[V], key: String): V =
    found.getOrElse(throw new NoSuchElementException(s"no result for key $key"))

  private def medium(ctx: Context[Unit, ?]): Option[String] = ctx.argOpt[String]("medium")

  private def first(ctx: Context[Unit, ?]): Int = ctx.argOpt[Int]("first").getOrElse(Int.MaxValue)

  private def room(id: Option[String]): Option[Room] = id.map(key => required(rooms.find(_.id == key), key))

  private def artist(id: Option[String]): Option[Artist] = id.map(key => required(artists.find(_.id == key), key))

  /** The fields that have a resolver in Torpor. Each other field is read from the value of its parent. */
  private val resolved: Map[(String, String), Naive] = Map(
    ("Query", "rooms")      -> ((_, _) => rooms),
    ("Query", "room")       -> ((_, ctx) => rooms.find(_.id == ctx.arg[String]("id"))),
    ("Query", "exhibit")    -> ((_, ctx) => exhibit(ctx.arg[String]("id"))),
    ("Query", "featured")   -> ((_, _) => featured),
    ("Query", "artists")    -> ((_, ctx) => ctx.arg[Seq[String]]("ids").map(id => artists.find(_.id == id))),
    ("Query", "count")      -> ((_, ctx) => exhibits.count(mediumOf(_) == ctx.arg[String]("medium"))),
    ("Query", "fragile")    -> ((_, _) => throw new Unavailable("fragile")),
    ("Painting", "room")    -> ((parent, _) => room(parent.asInstanceOf[Painting].roomId)),
    ("Sculpture", "room")   -> ((parent, _) => room(parent.asInstanceOf[Sculpture].roomId)),
    ("Painting", "artist")  -> ((parent, _) => artist(Some(parent.asInstanceOf[Painting].artistId))),
    ("Sculpture", "artist") -> ((parent, _) => artist(parent.asInstanceOf[Sculpture].artistId)),
    ("Room", "exhibits")    -> { (parent, ctx) =>
      val id = parent.asInstanceOf[Room].id
      exhibits
        .filter(exhibit => roomOf(exhibit).contains(id) && medium(ctx).forall(_ == mediumOf(exhibit)))
        .take(first(ctx))
    },
    ("Room", "curator")     -> ((parent, _) => artist(Some(parent.asInstanceOf[Room].curatorId))),
    ("Room", "audit")       -> ((_, _) => throw new Unavailable("audit")),
    ("Artist", "works")     -> { (parent, ctx) =>
      val works = exhibits.filter(exhibit => artistOf(exhibit).contains(parent.asInstanceOf[Artist].id))
      Option.when(works.nonEmpty)(works.take(first(ctx)))
    },
    ("Artist", "mentor")    -> ((parent, _) => artist(parent.asInstanceOf[Artist].mentorId))
  )

  private def member(parent: Any, name: String): Any = parent match {
    case product: Product =>
      product.productElementNames
        .zip(product.productIterator)
        .collectFirst { case (`name`, value) => value }
        .getOrElse {
          throw new IllegalStateException(s"${product.productPrefix} has no member $name")
        }
    case other            => throw new IllegalStateException(s"$other is not a value of a class")
  }

  /** Sangria reads a value of a schema that is built from SDL as it is: `null` for no value, and no `Option`. */
  private def plain(value: Any): Any = value match {
    case Some(inner)   => plain(inner)
    case None          => null
    case items: Seq[?] => items.map(plain).toVector
    case other         => other
  }

  private val fields = AnyFieldResolver[Unit] { case _ =>
    ctx =>
      val answer = resolved.get(ctx.parentType.name -> ctx.field.name) match {
        case Some(naive) => naive(ctx.value, ctx)
        case None        => member(ctx.value, ctx.field.name)
      }
      Action.defaultAction[Unit, Any](plain(answer))
  }

  private val classes = InstanceCheck.simple[Unit] {
    case product: Product => product.productPrefix
    case other            => other.getClass.getSimpleName
  }

  private val schema: Schema[Unit, Any] =
    Schema
      .buildFromAst[Unit](
        QueryParser.parse(Gallery.torpor.schema.render).get,
        AstSchemaBuilder.resolverBased[Unit](fields, classes)
      )
      .asInstanceOf[Schema[Unit, Any]]

  /** The values of the variables of a request, as Sangria reads them. A string is an enum value where the type says so,
    * because JSON has no other way to write one.
    */
  private given InputUnmarshaller[Value] with {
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
    def isEnumNode(node: Value): Boolean                         = node.isInstanceOf[Value.StringValue]
    def isScalarNode(node: Value): Boolean                       = node match {
      case _: Value.IntValue | _: Value.FloatValue | _: Value.StringValue | _: Value.BooleanValue => true
      case _                                                                                      => false
    }
    def isVariableNode(node: Value): Boolean                     = false
    def getVariableName(node: Value): String                     = throw new IllegalArgumentException("not a variable")
    def getScalarValue(node: Value): Any                         = getScalaScalarValue(node)
    def getScalaScalarValue(node: Value): Any                    = node match {
      case Value.IntValue(value) if value.isValidInt => value.toInt
      case Value.IntValue(value)                     => value
      case Value.FloatValue(value)                   => value
      case Value.StringValue(value)                  => value
      case Value.BooleanValue(value)                 => value
      case other                                     => other
    }
    def render(node: Value): String                              = node.toJson.noSpaces
  }

  private def json(value: ast.Value): Json = value match {
    case ast.ObjectValue(fields, _, _)  => Json.obj(fields.map(field => field.name -> json(field.value))*)
    case ast.ListValue(values, _, _)    => Json.fromValues(values.map(json))
    case ast.StringValue(v, _, _, _, _) => Json.fromString(v)
    case ast.EnumValue(v, _, _)         => Json.fromString(v)
    case ast.IntValue(v, _, _)          => Json.fromInt(v)
    case ast.BigIntValue(v, _, _)       => Json.fromBigInt(v)
    case ast.FloatValue(v, _, _)        => Json.fromDoubleOrNull(v)
    case ast.BigDecimalValue(v, _, _)   => Json.fromBigDecimal(v)
    case ast.BooleanValue(v, _, _)      => Json.fromBoolean(v)
    case _: ast.NullValue               => Json.Null
    case other                          => throw new IllegalStateException(s"not a value of a response: $other")
  }

  /** A failure of a resolver is an error at its field. Sangria prints the stack trace of a failure that it does not
    * know.
    */
  private val failures = ExceptionHandler { case (_, failure) =>
    HandledException(Option(failure.getMessage).getOrElse(failure.toString))
  }

  /** `Left` is a request that Sangria refuses before it runs. */
  def run(request: Request): IO[Either[String, Answer]] =
    IO.fromFuture(IO {
      given ExecutionContext = ExecutionContext.global
      Executor.execute(
        schema,
        QueryParser.parse(request.query).get,
        variables = Value.ObjectValue(request.variables.toList): Value,
        exceptionHandler = failures,
        queryValidator = QueryValidator.empty
      )
    }).map { result =>
      val response = json(result).hcursor
      val paths    =
        response.downField("errors").values.toList.flatten.map(_.hcursor.downField("path").focus.fold("")(_.noSpaces))
      Right(Answer(response.downField("data").focus.getOrElse(Json.Null), paths.sorted))
    }.recover { case refused: sangria.execution.QueryAnalysisError => Left(refused.getMessage) }
}
