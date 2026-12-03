package net.andimiller.torpor.core

/** The arguments of a field, or an input object inside them. The fragment macro gives the type one member for each
  * argument, such as `{ val id: Option[Long]; val species: Option["DOG" | "CAT"] }`, so that `args.id` compiles.
  *
  * The plan holds each argument as a value that the planner coerced. The fragment reads the values one time, before the
  * resolver runs, and the members read them back by name.
  */
final class Arguments private[torpor] (private val values: Map[String, Any]) extends Selectable {
  def selectDynamic(name: String): Any = values(name)

  override def equals(other: Any): Boolean = other match {
    case that: Arguments => values == that.values
    case _               => false
  }

  override def hashCode: Int = values.hashCode

  override def toString: String =
    values.toList.sortBy(_._1).map { case (name, value) => s"$name = $value" }.mkString("Arguments(", ", ", ")")
}

object Arguments {

  /** The type of an argument whose SDL type no known fragment declares. Nothing can read it, so a resolver that takes
    * it does not compile: name the fragment that declares `Name` in `schema.uses(…)`.
    */
  sealed trait Unknown[Name <: String]
}

/** How the arguments of one field are read: what the fragment macro saw in the SDL, as data. */
private[torpor] enum ArgumentShape {
  case IntShape, FloatShape, StringShape, BooleanShape

  /** A custom scalar that is JSON as it is: the part of an input object that refers to itself. */
  case Raw

  /** An enum with no binding: one of its values, as a `String`. */
  case OneOf(values: Set[String])

  /** A type with a binding. */
  case Bound(name: String)
  case Optional(of: ArgumentShape)
  case Many(of: ArgumentShape)
  case Record(fields: List[(String, ArgumentShape)])

  /** A type that no known fragment declares. */
  case Unknown(name: String)

  /** `Left` says why a value does not fit. The planner has coerced each argument to its SDL type, so a `Left` is a
    * bound type that its binding refuses, or a defect.
    */
  def read(value: Value, bindings: Map[String, TypeBinding[?, ?]]): Either[String, Any] = {
    def unexpected(wanted: String): Left[String, Nothing] = Left(s"expected $wanted, got $value")
    (this, value) match {
      case (Optional(_), Value.NullValue)                           => Right(None)
      case (Optional(of), _)                                        => of.read(value, bindings).map(Some(_))
      case (Many(of), Value.ListValue(values))                      =>
        values.foldRight[Either[String, List[Any]]](Right(Nil))((item, rest) =>
          for { tail <- rest; head <- of.read(item, bindings) } yield head :: tail
        )
      case (Many(_), _)                                             => unexpected("a list")
      case (Record(fields), Value.ObjectValue(supplied))            =>
        fields
          .foldLeft[Either[String, Map[String, Any]]](Right(Map.empty)) { case (read, (name, shape)) =>
            // an argument that is absent reads as null
            val field = supplied.collectFirst { case (`name`, found) => found }.getOrElse(Value.NullValue)
            read.flatMap(values =>
              shape.read(field, bindings).left.map(why => s"$name: $why").map(v => values + (name -> v))
            )
          }
          .map(new Arguments(_))
      case (Record(_), _)                                           => unexpected("an object")
      case (IntShape, Value.IntValue(int)) if int.isValidInt        => Right(int.toInt)
      case (IntShape, _)                                            => unexpected("an Int")
      case (FloatShape, Value.FloatValue(float))                    => Right(float.toDouble)
      case (FloatShape, Value.IntValue(int))                        => Right(int.toDouble)
      case (FloatShape, _)                                          => unexpected("a Float")
      case (StringShape, Value.StringValue(text))                   => Right(text)
      case (StringShape, _)                                         => unexpected("a String")
      case (BooleanShape, Value.BooleanValue(boolean))              => Right(boolean)
      case (BooleanShape, _)                                        => unexpected("a Boolean")
      case (Raw, _)                                                 => Right(value.toJson)
      case (OneOf(values), Value.EnumValue(text)) if values(text)   => Right(text)
      case (OneOf(values), Value.StringValue(text)) if values(text) => Right(text)
      case (OneOf(values), _)                                       => unexpected(s"one of ${values.toList.sorted.mkString(", ")}")
      case (Bound(name), _)                                         =>
        bindings.get(name) match {
          case Some(binding) => binding.read(value)
          case None          => Left(s"the fragment has no binding for $name; this is a defect of Torpor")
        }
      case (Unknown(name), _)                                       => Left(s"no known fragment declares the type $name")
    }
  }
}

private[torpor] object ArgumentShape {

  /** The shapes of the fields of a fragment as text, and back. The fragment macro writes this text into the code that
    * it generates, as one string literal. Each name is a GraphQL name, so it has letters, digits and `_` only.
    */
  def encode(shapes: List[(FieldCoordinate, ArgumentShape)]): String =
    shapes.map { case (field, shape) => s"${field.parentType}.${field.field}=${encodeOne(shape)}" }.mkString("\n")

  def decode(text: String): Map[FieldCoordinate, ArgumentShape]      =
    text.linesIterator
      .filter(_.nonEmpty)
      .map { line =>
        val (field, shape) = line.splitAt(line.indexOf('='))
        val (parent, name) = field.splitAt(field.indexOf('.'))
        FieldCoordinate(parent, name.drop(1)) -> new Decoder(shape.drop(1)).shape()
      }
      .toMap

  private def encodeOne(shape: ArgumentShape): String = shape match {
    case IntShape       => "I"
    case FloatShape     => "F"
    case StringShape    => "S"
    case BooleanShape   => "B"
    case Raw            => "R"
    case OneOf(values)  => values.toList.sorted.mkString("(", "|", ")")
    case Bound(name)    => s"<$name>"
    case Unknown(name)  => s"!$name;"
    case Optional(of)   => "?" + encodeOne(of)
    case Many(of)       => "*" + encodeOne(of)
    case Record(fields) => fields.map { case (name, field) => s"$name:${encodeOne(field)}" }.mkString("{", ",", "}")
  }

  private final class Decoder(text: String) {
    private var at = 0

    private def until(end: Char): String = {
      val stop  = text.indexOf(end.toInt, at)
      val found = text.substring(at, stop)
      at = stop + 1
      found
    }

    def shape(): ArgumentShape = {
      val head = text.charAt(at)
      at += 1
      head match {
        case 'I'   => IntShape
        case 'F'   => FloatShape
        case 'S'   => StringShape
        case 'B'   => BooleanShape
        case 'R'   => Raw
        case '('   => OneOf(until(')').split('|').toSet)
        case '<'   => Bound(until('>'))
        case '!'   => Unknown(until(';'))
        case '?'   => Optional(shape())
        case '*'   => Many(shape())
        case '{'   =>
          val fields = List.newBuilder[(String, ArgumentShape)]
          while (text.charAt(at) != '}') {
            val name = until(':')
            fields += (name -> shape())
            if (text.charAt(at) == ',') at += 1
          }
          at += 1
          Record(fields.result())
        case other => throw new IllegalStateException(s"not the shape of an argument: '$other' in $text")
      }
    }
  }
}
