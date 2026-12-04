package net.andimiller.torpor.client

import java.util.concurrent.ConcurrentHashMap

import cats.syntax.all.*
import net.andimiller.torpor.core.{Binding, Bindings, ServerBinding, TypeBinding}
import net.andimiller.torpor.schema.{Schema, SdlFragment, TypeKind}

import scala.quoted.*

/** What the client's macros share: reading a string and a schema at compile time, and the shape of a Scala type. */
private[client] object MacroSupport {

  /** A string the compiler can read now: a literal, a constant such as an `inline val`, or literals and constants put
    * together with `+`, with `s"…"`, or trimmed with `stripMargin`. That lets several operations share a selection.
    */
  def constant(expr: Expr[String])(using Quotes): Option[String] = {
    import quotes.reflect.*
    expr match {
      case Expr(value)                                                     => Some(value)
      case '{ ($left: String) + ($right: String) }                         => (constant(left), constant(right)).mapN(_ + _)
      case '{ scala.Predef.augmentString($text).stripMargin }              => constant(text).map(_.stripMargin)
      case '{ StringContext(${ Varargs(parts) }*).s(${ Varargs(args) }*) } =>
        val texts  = parts.toList.traverse(constant).map(_.map(StringContext.processEscapes))
        val values = args.toList.traverse {
          case '{ $arg: String } => constant(arg)
          case _                 => None
        }
        (texts, values).mapN((texts, values) => texts.zipAll(values, "", "").map(_ + _).mkString)
      case other                                                           =>
        other.asTerm.tpe.widenTermRefByName.dealias match {
          case ConstantType(StringConstant(value)) => Some(value)
          case _                                   => None
        }
    }
  }

  /** The operation's text, or a compile error saying what it may be built from. */
  def document(expr: Expr[String])(using Quotes): String =
    constant(expr).getOrElse(
      quotes.reflect.report.errorAndAbort(
        "the operation must be a constant string: a literal, or literals and inline vals joined with s\"…\" or +"
      )
    )

  /** The schema an `Api` value's type names: the SDL itself, as a literal type. */
  def schema[Sdl <: String: Type](using Quotes): Schema = {
    import quotes.reflect.*
    TypeRepr.of[Sdl].dealias match {
      case ConstantType(StringConstant(sdl)) => schemaInSdl(sdl)
      case other                             => report.errorAndAbort(s"expected the schema as a literal type, found ${other.show}")
    }
  }

  /** The schema in the SDL, or a compile error. */
  def schemaInSdl(sdl: String)(using Quotes): Schema = parsed("schema", sdl)

  // every operation and every call of one reads the schema, so each text is parsed once per compiler
  private val schemas = new ConcurrentHashMap[String, Schema]

  private def parsed(label: String, sdl: String)(using Quotes): Schema = {
    import quotes.reflect.*
    Option(schemas.get(sdl)).getOrElse {
      Schema.merge(List(SdlFragment(label, sdl))) match {
        case Left(errors)  => report.errorAndAbort(errors.toChain.toList.map(_.render).mkString("\n"))
        case Right(merged) =>
          schemas.put(sdl, merged)
          merged
      }
    }
  }

  def schemaText(expr: Expr[String])(using Quotes): String =
    constant(expr).getOrElse(
      quotes.reflect.report.errorAndAbort("the schema must be a constant string: a literal, or an inline val")
    )

  /** The kind of a binding that an `Api` takes. */
  enum BindingKind {
    case Scalar, Enumeration, Field
  }

  /** A tuple type of the given types. */
  def tupleOf(using q: Quotes)(types: List[q.reflect.TypeRepr]): q.reflect.TypeRepr = {
    import q.reflect.*
    types.foldRight(TypeRepr.of[EmptyTuple])((head, tail) => TypeRepr.of[*:].appliedTo(List(head, tail)))
  }

  /** Each binding in the type of what `Api.binds` got: a `Binding`, a `ClientBinding`, or the bindings of a `Bindings`
    * value. A `ServerBinding` is for a server, and is a compile error.
    */
  def bindingTypes(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    def group(inside: TypeRepr): List[TypeRepr] = inside.dealias.asType match {
      case '[EmptyTuple] => Nil
      case '[h *: t]     => bindingTypes(TypeRepr.of[h]) ++ group(TypeRepr.of[t])
      case _             => bindingTypes(inside)
    }
    if (tpe <:< TypeRepr.of[ServerBinding[?, ?]])
      report.errorAndAbort(
        s"${tpe.show} is a ServerBinding, which a server takes and a client does not. Put the bindings that the " +
          "server and its clients share in a Bindings value of their own, and give the client that value"
      )
    else if (tpe <:< TypeRepr.of[Binding[?, ?]] || tpe <:< TypeRepr.of[ClientBinding[?, ?]]) List(tpe)
    else
      tpe.baseType(TypeRepr.of[Bindings].typeSymbol) match {
        case AppliedType(_, List(inside)) => group(inside)
        case _                            =>
          report.errorAndAbort(
            s"the type of this value does not say which bindings it has: ${tpe.show}. Give the Bindings value with " +
              "the type that the compiler gave it"
          )
      }
  }

  /** The bindings in the type of an `Api`: the kind, the name, and the Scala type of each. */
  def boundTypes[Bound <: Tuple: Type](using q: Quotes): List[(BindingKind, String, q.reflect.TypeRepr)] = {
    import q.reflect.*
    def each(tpe: TypeRepr): List[TypeRepr] = tpe.dealias.asType match {
      case '[EmptyTuple] => Nil
      case '[h *: t]     => TypeRepr.of[h] :: each(TypeRepr.of[t])
      case _             => Nil
    }
    each(TypeRepr.of[Bound]).map { tpe =>
      val base = if (tpe <:< TypeRepr.of[ClientBinding[?, ?]]) TypeRepr.of[ClientBinding] else TypeRepr.of[TypeBinding]
      val kind =
        if (tpe <:< TypeRepr.of[ClientBinding[?, ?]]) BindingKind.Field
        else if (tpe <:< TypeRepr.of[Binding.Enumeration[?, ?]]) BindingKind.Enumeration
        else BindingKind.Scalar
      tpe.baseType(base.typeSymbol) match {
        case AppliedType(_, List(ConstantType(StringConstant(name)), scala)) => (kind, name, scala)
        case _                                                               =>
          report.errorAndAbort(
            s"the name of a binding must be a string literal, such as Binding.scalar[\"Date\", …]; got ${tpe.show}"
          )
      }
    }
  }

  /** What is wrong with the bindings of an `Api`, for its schema. A `Binding` of a type that the schema does not have
    * is for another API that shares it, and is not wrong. A `ClientBinding` is for this API only, so its field must be
    * in the schema.
    */
  def checkBindings[Bound <: Tuple: Type](schema: Schema)(using q: Quotes): List[String] = {
    import q.reflect.*
    val bound    = boundTypes[Bound]
    val builtins = Set("Int", "Float", "String", "Boolean", "ID")
    val twice    = bound.groupBy(_._2).collect {
      case (name, same) if same.size > 1 => s"$name has ${same.size} bindings; give one"
    }
    val wrong    = bound.flatMap { case (kind, name, scala) =>
      kind match {
        case BindingKind.Scalar      =>
          schema.types.get(name).filterNot(_ => builtins(name)) match {
            case Some(tpe) if tpe.kind != TypeKind.ScalarType && tpe.kind != TypeKind.EnumType =>
              List(s"$name is a ${tpe.kind.label}, and Binding.scalar is for a scalar or an enum")
            case _                                                                             => Nil
          }
        case BindingKind.Enumeration =>
          schema.types.get(name) match {
            case Some(tpe) if tpe.kind != TypeKind.EnumType =>
              List(s"$name is a ${tpe.kind.label}, and Binding.enumeration is for an enum")
            case Some(tpe)                                  =>
              val cases   = scala.typeSymbol.children.map(_.name).toSet
              val values  = tpe.enumValues.map(_.name).toSet
              val missing = (values -- cases).toList.sorted
              val extra   = (cases -- values).toList.sorted
              Option
                .when(cases != values)(
                  s"the cases of ${scala.typeSymbol.name} are not the values of the SDL enum $name" +
                    (if (missing.nonEmpty) s"; no case for ${missing.mkString(", ")}" else "") +
                    (if (extra.nonEmpty) s"; no SDL value for ${extra.mkString(", ")}" else "")
                )
                .toList
            case None                                       => Nil
          }
        case BindingKind.Field       =>
          name.split('.') match {
            case Array(owner, field) =>
              schema.types.get(owner).flatMap(_.fields.find(_.name == field)) match {
                case None             => List(s"ClientBinding.field[\"$name\", …]: the schema has no field $name")
                case Some(definition) =>
                  val kind = schema.types.get(definition.tpe.named).map(_.kind)
                  Option
                    .when(kind.exists(kind => kind != TypeKind.ScalarType && kind != TypeKind.EnumType))(
                      s"ClientBinding.field[\"$name\", …]: $name is a ${definition.tpe.named}, and a field binding " +
                        "is for a field of a scalar or an enum"
                    )
                    .toList
              }
            case _                   =>
              List(s"ClientBinding.field[\"$name\", …]: name the field as Type.field, such as \"Pet.id\"")
          }
      }
    }
    twice.toList.sorted ++ wrong
  }

  // collections that are not an `Iterable`, by the name of their class
  private val collections = Set("NonEmptyList", "NonEmptyVector", "NonEmptyChain", "NonEmptySeq", "Chain")

  /** The string literals a type is a union of, if it is one: `"DOG"`, or `"DOG" | "CAT"`. */
  def literals(using q: Quotes)(tpe: q.reflect.TypeRepr): Option[List[String]] = {
    import q.reflect.*
    tpe.dealias match {
      case ConstantType(StringConstant(value)) => Some(List(value))
      case OrType(left, right)                 => (literals(left), literals(right)).mapN(_ ++ _)
      case _                                   => None
    }
  }

  /** The shape of a type: see [[Shape]]. An `InputObject` built with `input(…)` is a record of the fields it was given.
    * A value class is the shape of the one value it wraps. A value of the Scala type of a binding is [[Shape.Bound]].
    */
  def shape(using q: Quotes)(tpe: q.reflect.TypeRepr, bound: List[(String, q.reflect.TypeRepr)]): Shape = {
    import q.reflect.*

    val optionSymbol   = TypeRepr.of[Option[Any]].typeSymbol
    val iterableSymbol = TypeRepr.of[Iterable[Any]].typeSymbol
    val inputSymbol    = TypeRepr.of[InputObject[EmptyTuple]].typeSymbol

    def fields(spec: TypeRepr, within: Set[String]): List[(String, Shape)] = spec.dealias match {
      case AppliedType(_, List(AppliedType(_, List(ConstantType(StringConstant(name)), value)), rest)) =>
        (name -> of(value, within)) :: fields(rest, within)
      case _                                                                                           => Nil
    }

    /** The types of a union type, or the type itself. */
    def alternatives(spec: TypeRepr): List[TypeRepr] = spec.dealias match {
      case OrType(left, right) => alternatives(left) ++ alternatives(right)
      case other               => List(other)
    }

    /** Whether a tuple type spells out every element, as the fields of one `input(…)` do. */
    def known(spec: TypeRepr): Boolean = spec.dealias match {
      case AppliedType(cons, List(_, rest)) if cons.typeSymbol == TypeRepr.of[*:].typeSymbol => known(rest)
      case other                                                                             => other =:= TypeRepr.of[EmptyTuple]
    }

    def of(tpe: TypeRepr, within: Set[String]): Shape = {
      val dealiased = tpe.dealias
      val names     =
        if (dealiased =:= TypeRepr.of[Nothing] || dealiased =:= TypeRepr.of[Null]) Nil
        else bound.collect { case (name, scala) if dealiased <:< scala => name }
      if (names.nonEmpty) Shape.Bound(names, plain(dealiased, within)) else plain(dealiased, within)
    }

    def plain(dealiased: TypeRepr, within: Set[String]): Shape = {
      val symbol = dealiased.typeSymbol
      dealiased match {
        case _ if literals(dealiased).isDefined                                                       =>
          Shape.Literals(literals(dealiased).get)
        case _ if dealiased =:= TypeRepr.of[Null]                                                     =>
          Shape.Null
        // the element type of `Nil`, and what `None` holds: a value of it fits anywhere
        case _ if dealiased =:= TypeRepr.of[Nothing]                                                  =>
          Shape.Trusted("Nothing")
        // a value class wraps one value, such as an id: it is written as that value
        case _
            if symbol.isClassDef && symbol.flags.is(Flags.Case) && dealiased <:< TypeRepr.of[AnyVal] &&
              symbol.caseFields.size == 1 =>
          of(dealiased.memberType(symbol.caseFields.head), within)
        // `Some(1)` and `None` are options too
        case _ if dealiased <:< TypeRepr.of[Option[Any]]                                              =>
          dealiased.baseType(optionSymbol) match {
            case AppliedType(_, List(of1)) => Shape.Optional(of(of1, within))
            case _                         => Shape.Optional(Shape.Leaf("Nothing"))
          }
        // the input objects of one collection have a union of their fields as the type of their fields
        case AppliedType(_, List(spec)) if symbol == inputSymbol && !alternatives(spec).forall(known) =>
          Shape.Leaf("input(…)")
        case AppliedType(_, List(spec)) if symbol == inputSymbol                                      =>
          alternatives(spec).map(each => Shape.Record("input(…)", fields(each, within))) match {
            case List(one) => one
            case several   => Shape.Alternatives(several)
          }
        case AppliedType(_, List(of1)) if collections(symbol.name)                                    =>
          Shape.Many(of(of1, within))
        case _ if dealiased <:< TypeRepr.of[Iterable[Any]] && !(dealiased <:< TypeRepr.of[Map[?, ?]]) =>
          dealiased.baseType(iterableSymbol) match {
            case AppliedType(_, List(of1)) => Shape.Many(of(of1, within))
            case _                         => Shape.Leaf(symbol.name)
          }
        // a sealed trait, such as `Json`, is never an input object
        case _ if symbol.isClassDef && symbol.flags.is(Flags.Sealed) && !symbol.flags.is(Flags.Case)  =>
          Shape.Sealed(symbol.name, symbol.children.map(child => of(child.typeRef, within + symbol.fullName)))
        // a recursive case class is checked once: beneath itself it is taken on trust
        case _ if symbol.isClassDef && symbol.flags.is(Flags.Case) && !within(symbol.fullName)        =>
          Shape.Record(
            symbol.name,
            symbol.caseFields.map(field => field.name -> of(dealiased.memberType(field), within + symbol.fullName))
          )
        case _                                                                                        =>
          Shape.Leaf(symbol.name)
      }
    }

    of(tpe, Set.empty)
  }
}
