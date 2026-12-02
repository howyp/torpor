package net.andimiller.torpor.conformance.differential

import net.andimiller.torpor.core.{TypeRef, Value}
import net.andimiller.torpor.schema.{FieldDef, InputValueDef, Schema, TypeDef, TypeKind}
import org.scalacheck.Gen

import scala.collection.mutable

/** A request that the generator made: the document, and a value for each variable that it declares. */
final case class Request(query: String, variables: Map[String, Value])

/** Makes queries that are valid for a schema, from the schema. A query has each thing that changes how a server reads
  * it: aliases, arguments as literals and as variables, `@skip` and `@include`, inline fragments with and without a
  * type condition, named fragments, the same field more than one time, and `__typename`.
  *
  * `values` gives the values that are worth sending for a scalar argument, by the name of the argument. An argument
  * that it does not have gets a value from its type.
  */
final class QueryGen(
    schema: Schema,
    values: Map[String, List[String]],
    shapes: QueryGen.Shapes = QueryGen.Shapes.all,
    maxDepth: Int = 4
) {

  private def typeOf(name: String): TypeDef = schema.types(name)

  private def isComposite(name: String): Boolean = schema.types.get(name).exists { tpe =>
    tpe.kind == TypeKind.ObjectType || tpe.kind == TypeKind.InterfaceType || tpe.kind == TypeKind.UnionType
  }

  private def render(ref: TypeRef): String = ref match {
    case TypeRef.Named(name) => name
    case TypeRef.ListOf(of)  => s"[${render(of)}]"
    case TypeRef.NonNull(of) => s"${render(of)}!"
  }

  /** The object types that a value of this type can be. */
  private def possible(name: String): List[String] = {
    val tpe = typeOf(name)
    tpe.kind match {
      case TypeKind.UnionType     => tpe.unionMembers
      case TypeKind.InterfaceType =>
        schema.types.values
          .filter(t => t.kind == TypeKind.ObjectType && t.interfaces.contains(name))
          .map(_.name)
          .toList
          .sorted
      case _                      => List(name)
    }
  }

  /** The types that a fragment inside a selection on this type can name: each one has a value in common with it. */
  private def conditions(name: String): List[String] = {
    val objects    = possible(name)
    val interfaces = objects.flatMap(typeOf(_).interfaces)
    (name :: objects ++ interfaces).distinct
  }

  // ---- values ----

  private def literal(value: Value): String = value match {
    case Value.IntValue(v)      => v.toString
    case Value.FloatValue(v)    => v.toString
    case Value.StringValue(v)   => "\"" + v + "\""
    case Value.BooleanValue(v)  => v.toString
    case Value.EnumValue(v)     => v
    case Value.NullValue        => "null"
    case Value.ListValue(vs)    => vs.map(literal).mkString("[", ", ", "]")
    case Value.ObjectValue(fs)  => fs.map((name, v) => s"$name: ${literal(v)}").mkString("{", ", ", "}")
    case Value.VariableValue(n) => "$" + n
  }

  /** A value of a type. `asVariable` is for the JSON of a variable, where an enum value is a string. */
  private def valueOf(argument: String, ref: TypeRef, asVariable: Boolean): Gen[Value] = ref match {
    case TypeRef.NonNull(of) => required(argument, of, asVariable)
    case nullable            => Gen.frequency(1 -> Gen.const(Value.NullValue), 6 -> required(argument, nullable, asVariable))
  }

  private def required(argument: String, ref: TypeRef, asVariable: Boolean): Gen[Value] = ref match {
    case TypeRef.NonNull(of)                           => required(argument, of, asVariable)
    case TypeRef.ListOf(of)                            =>
      Gen.choose(0, 3).flatMap(Gen.listOfN(_, valueOf(argument, of, asVariable))).map(Value.ListValue(_))
    case TypeRef.Named("Int")                          => Gen.choose(-1, 4).map(n => Value.IntValue(BigInt(n)))
    case TypeRef.Named("Float")                        => Gen.oneOf(0.5, 2.0, -1.25).map(n => Value.FloatValue(BigDecimal(n)))
    case TypeRef.Named("Boolean")                      => Gen.oneOf(true, false).map(Value.BooleanValue(_))
    case TypeRef.Named("String") | TypeRef.Named("ID") =>
      Gen.oneOf(values.getOrElse(argument, List("a", "b"))).map(Value.StringValue(_))
    case TypeRef.Named(name)                           =>
      val tpe = typeOf(name)
      tpe.kind match {
        case TypeKind.EnumType        =>
          Gen.oneOf(tpe.enumValues.map(_.name)).map(v => if (asVariable) Value.StringValue(v) else Value.EnumValue(v))
        case TypeKind.InputObjectType =>
          Gen
            .sequence[List[(String, Value)], (String, Value)](
              tpe.fields.map(field => valueOf(field.name, field.tpe, asVariable).map(field.name -> _))
            )
            .map(Value.ObjectValue(_))
        case other                    => Gen.fail
      }
  }

  // ---- one document ----

  /** The response keys of one selection set, with the fragments that are spread into it. Two selections with one key
    * must be the same field with the same arguments, so the generator gives the second one an alias if it is not.
    */
  private final class Keys {
    val byKey = mutable.Map.empty[String, (String, Keys)]
  }

  /** Where a selection set is: the object types that a value can be there, and if a fragment made them fewer. */
  private final case class At(live: Set[String], narrowed: Boolean)

  private final class Document {
    private var counter = 0
    val variables       = mutable.ListBuffer.empty[(String, String, Value)]
    val fragments       = mutable.ListBuffer.empty[String]

    def fresh(prefix: String): String = { counter += 1; s"$prefix$counter" }

    private def flag: Gen[String] =
      Gen.oneOf(true, false).flatMap { value =>
        Gen.frequency(
          2 -> Gen.const(value.toString),
          1 -> Gen.delay {
            val name = fresh("b")
            variables += ((name, "Boolean!", Value.BooleanValue(value)))
            Gen.const("$" + name)
          }
        )
      }

    private def directives: Gen[String] =
      Gen.frequency(
        8 -> Gen.const(""),
        1 -> flag.map(v => s" @skip(if: $v)"),
        1 -> flag.map(v => s" @include(if: $v)")
      )

    private def argument(definition: InputValueDef): Gen[Option[String]] = {
      val optional   = !definition.tpe.isNonNull || definition.hasDefault
      val asLiteral  = valueOf(definition.name, definition.tpe, asVariable = false).map(v => Some(literal(v)))
      val asVariable = valueOf(definition.name, definition.tpe, asVariable = true).flatMap { value =>
        Gen.delay {
          val name = fresh("v")
          variables += ((name, render(definition.tpe), value))
          Gen.const(Some("$" + name))
        }
      }
      Gen.frequency((if (optional) 2 else 0) -> Gen.const(None), 4 -> asLiteral, 2 -> asVariable)
    }

    private def arguments(field: FieldDef): Gen[String] =
      Gen
        .sequence[List[Option[String]], Option[String]](
          field.args.map(a => argument(a).map(_.map(v => s"${a.name}: $v")))
        )
        .map {
          _.flatten match {
            case Nil  => ""
            case some => some.mkString("(", ", ", ")")
          }
        }

    private def field(definition: FieldDef, keys: Keys, depth: Int, at: At, marked: Boolean = true): Gen[String] =
      for {
        args       <- arguments(definition)
        // with the shape off, a key that is there under other types is not the same selection
        types       = if (shapes.oneKeyUnderTwoConditions) "" else at.live.toList.sorted.mkString(" on ", "|", "")
        signature   = s"${definition.name}$args:${render(definition.tpe)}$types"
        wantsAlias <- Gen.frequency(4 -> false, 1 -> true)
        reusable    = keys.byKey.get(definition.name).exists(_._1 == signature)
        key         = if (wantsAlias || (keys.byKey.contains(definition.name) && !reusable)) fresh("f") else definition.name
        child       = keys.byKey.get(key).map(_._2).getOrElse(new Keys)
        _           = keys.byKey.update(key, (signature, child))
        marks      <- if (marked) directives else Gen.const("")
        body       <- if (isComposite(definition.tpe.named))
                        selectionSet(
                          definition.tpe.named,
                          child,
                          depth - 1,
                          At(possible(definition.tpe.named).toSet, false),
                          anchored = true
                        )
                          .map(" " + _)
                      else Gen.const("")
      } yield (if (key == definition.name) "" else s"$key: ") + definition.name + args + marks + body

    private def typename(keys: Keys): Gen[String]                                     =
      Gen.frequency(3 -> Gen.const("__typename"), 1 -> Gen.delay(Gen.const(s"${fresh("t")}: __typename")))

    private def fragment(parent: String, keys: Keys, depth: Int, at: At): Gen[String] =
      for {
        condition <- Gen.oneOf(conditions(parent).filter { condition =>
                       shapes.fragmentsThatCannotApply || possible(condition).exists(at.live)
                     })
        marks     <- directives
        inside     = At(at.live.intersect(possible(condition).toSet), at.narrowed || condition != parent)
        body      <- selectionSet(condition, keys, depth, inside)
        bare       = if (condition == parent && shapes.bareFragments) 2 else 0
        shape     <- Gen.frequency(3 -> "on", 2 -> "named", bare -> "bare")
      } yield shape match {
        case "named" =>
          val name = fresh("F")
          fragments += s"fragment $name on $condition $body"
          s"...$name$marks"
        case "bare"  => s"...$marks $body"
        case _       => s"... on $condition$marks $body"
      }

    /** `anchored` is for the selection set of a field: where the shapes say so, it starts with a field that no
      * directive can remove.
      */
    def selectionSet(parent: String, keys: Keys, depth: Int, at: At, anchored: Boolean = false): Gen[String] = {
      val tpe       = typeOf(parent)
      val usable    = tpe.fields.filter(field => depth > 1 || !isComposite(field.tpe.named))
      val oneField  = if (usable.isEmpty) None else Some(Gen.oneOf(usable).flatMap(field(_, keys, depth, at)))
      val selection = Gen.frequency(
        List(
          oneField.map(8                                                                -> _),
          Option.when(shapes.typenameInFragments || !at.narrowed || oneField.isEmpty)(1 -> typename(keys)),
          Option.when(depth > 1)((if (tpe.kind == TypeKind.ObjectType) 2 else 5)        -> fragment(parent, keys, depth, at))
        ).flatten*
      )
      val leaves    = tpe.fields.filterNot(field => isComposite(field.tpe.named))
      val anchor    =
        if (!anchored || shapes.emptySelections) Gen.const(List.empty[String])
        else if (leaves.isEmpty) Gen.const(List("__typename"))
        else Gen.oneOf(leaves).flatMap(field(_, keys, depth, at, marked = false)).map(List(_))
      for {
        first <- anchor
        count <- Gen.choose(1, 4)
        rest  <- Gen.listOfN(count, selection)
      } yield (first ++ rest).mkString("{ ", " ", " }")
    }
  }

  val request: Gen[Request] = Gen.delay {
    val document = new Document
    val root     = schema.query.get
    document.selectionSet(root, new Keys, maxDepth, At(Set(root), false), anchored = true).map { body =>
      val declared = document.variables.toList.map((name, tpe, _) => s"$$$name: $tpe")
      val head     = if (declared.isEmpty) "query" else declared.mkString("query(", ", ", ")")
      Request(
        query = (s"$head $body" :: document.fragments.toList).mkString("\n"),
        variables = document.variables.toList.map((name, _, value) => name -> value).toMap
      )
    }
  }
}

object QueryGen {

  /** The shapes of a query that the generator can leave out. Each one is valid GraphQL. A suite turns one off to keep a
    * known defect out of its queries, and has a test of its own for that defect.
    */
  final case class Shapes(
      /** `... { id }`: an inline fragment with no type condition. */
      bareFragments: Boolean,
      /** `__typename` inside a fragment that has fewer types than the field that it is in. */
      typenameInFragments: Boolean,
      /** A fragment on a type that no value can be at that place, such as `... on Cat` inside `... on Dog`. */
      fragmentsThatCannotApply: Boolean,
      /** A selection set where `@skip` or `@include` can remove each field, such as `{ name @skip(if: true) }`. */
      emptySelections: Boolean,
      /** One response key inside a fragment and outside it, such as `{ id ... on Cat { id } }`. */
      oneKeyUnderTwoConditions: Boolean
  )

  object Shapes {
    val all: Shapes = Shapes(
      bareFragments = true,
      typenameInFragments = true,
      fragmentsThatCannotApply = true,
      emptySelections = true,
      oneKeyUnderTwoConditions = true
    )
  }
}
