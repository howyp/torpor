package net.andimiller.torpor.client

import io.circe.{Decoder, Json, JsonObject}
import net.andimiller.torpor.client.MacroSupport.BindingKind
import net.andimiller.torpor.schema.{Executable, ExecutableDocument, Schema, TypeKind, TypeRef as GqlType}

import scala.collection.mutable.ListBuffer
import scala.quoted.*

/** The macros behind `Api.operation`, calling a typed operation, and `input(…)`. */
object TypedMacro {

  /** Types an operation from the schema: a [[Record]] refined with the fields the document selects, a decoder for it,
    * and the variables the document declares.
    *
    * A GraphQL type becomes a Scala type the way the server's `schema` macro types arguments: nullable is `Option`, a
    * list is `List`, an object is a nested record. A field selected in a fragment only some types match, or behind
    * `@skip` or `@include`, is an `Option` too. A leaf is read as the type of its binding: a `ClientBinding.field` of
    * the field (`Pet.id`), then a `Binding` of its type (`ID`).
    *
    * The document is sent with `__typename` in each selection set of a union or an interface, so that a record of one
    * of these has a view of each type it can be, `asOwner`, `asShelter`: the record as that type, when it is one.
    */
  def typed[Sdl <: String: Type, Bound <: Tuple: Type](
      api: Expr[Api[Sdl, Bound]],
      document: Expr[String]
  )(using Quotes): Expr[TypedOperation[?, ?, ?, ?]] = {
    import quotes.reflect.*

    val schema = MacroSupport.schema[Sdl]
    val text   = MacroSupport.document(document)
    val bound  = MacroSupport.boundTypes[Bound]
    val fields = bound.collect { case (BindingKind.Field, name, scala) => name -> scala }.toMap
    val types  = bound.collect { case (kind, name, scala) if kind != BindingKind.Field => name -> scala }.toMap

    def literal(value: String): TypeRepr = ConstantType(StringConstant(value))

    def validate(query: String) = Executable.validate(schema, query) match {
      case Left(errors) =>
        report.errorAndAbort(
          errors.toChain.toList.map(_.render).mkString("the operation does not fit the schema:\n  ", "\n  ", "")
        )
      case Right(valid) => valid
    }
    val query                   = Executable.withTypenames(schema, validate(text))
    val validated               = validate(query)
    val check                   = new Check(schema, validated.document)
    val problems                = ListBuffer.empty[String]

    /** A union of string literals, such as `"DOG" | "CAT"`, and a decoder that accepts only those. */
    def oneOf(values: List[String], what: String): (TypeRepr, Expr[Decoder[?]]) = {
      val tpe      = values.map(value => literal(value)).reduceLeft[TypeRepr](OrType(_, _))
      val expected = Expr(values)
      val decoder  = '{
        Decoder.decodeString.emap { value =>
          if ($expected.contains(value)) Right(value)
          else Left(s"$value is not a value of ${${ Expr(what) }}: ${$expected.mkString(", ")}")
        }
      }
      (tpe, decoder)
    }

    /** The type a leaf is read as, and its decoder: that of a binding, or the Scala type of a built-in scalar. An enum
      * with no binding is the union of its values as literals. A custom scalar with no binding is a compile error.
      */
    def leaf(field: Check.Field, name: String): (TypeRepr, Expr[Decoder[?]]) = {
      val coordinate = s"${field.owner}.${field.name}"
      fields.get(coordinate).map(coordinate -> _).orElse(types.get(name).map(name -> _)) match {
        case Some((key, scala)) => (scala, '{ $api.decoders(${ Expr(key) }) })
        case None               =>
          (name, schema.types.get(name)) match {
            case ("Int", _)                                                    => (TypeRepr.of[Int], '{ Decoder.decodeInt })
            case ("Float", _)                                                  => (TypeRepr.of[Double], '{ Decoder.decodeDouble })
            case ("Boolean", _)                                                => (TypeRepr.of[Boolean], '{ Decoder.decodeBoolean })
            case ("String" | "ID", _)                                          => (TypeRepr.of[String], '{ Decoder.decodeString })
            case (_, Some(definition)) if definition.kind == TypeKind.EnumType =>
              oneOf(definition.enumValues.map(_.name), s"enum $name")
            case _                                                             =>
              problems += s"$coordinate is the scalar $name, which has no binding. Give Binding.scalar[\"$name\", A] " +
                "to Api.binds; for JSON as it is, A is io.circe.Json"
              (TypeRepr.of[Json], '{ Decoder.decodeJson })
          }
      }
    }

    /** An `Option` of a type, read with its decoder when the value is there. */
    def optional(tpe: TypeRepr, decoder: Expr[Decoder[?]]): (TypeRepr, Expr[Decoder[?]]) =
      (TypeRepr.of[Option].appliedTo(tpe), '{ Decoder.decodeOption(using $decoder.asInstanceOf[Decoder[Any]]) })

    /** A record of the fields selected on an object. `__typename` is the literal names of the types the object can be.
      * A union or an interface also gets one member per type that it can be, `asOwner`, `asShelter`: the record as that
      * type, when it is one.
      */
    def record(selections: Check.Selections, path: String): (TypeRepr, Expr[Decoder[?]]) = {
      val selected                                                                                = check.fields(selections)
      val members                                                                                 = check.possibleTypes(selections.parent)
      val fields                                                                                  = selected.map { field =>
        val (tpe, decoder) =
          if (field.name == "__typename") {
            val (literals, decoder) = oneOf(members, s"a type that ${selections.parent} can be")
            if (field.conditional) optional(literals, decoder) else (literals, decoder)
          } else value(field, field.tpe, field.conditional, s"$path.${field.key}")
        (field.key, tpe, decoder)
      }
      val abstractType                                                                            = schema.types
        .get(selections.parent)
        .exists(tpe => tpe.kind == TypeKind.UnionType || tpe.kind == TypeKind.InterfaceType)
      val typename                                                                                =
        selected.find(field => field.name == "__typename" && field.key == "__typename" && !field.conditional)
      val views                                                                                   =
        if (abstractType) typename.toList.flatMap { field =>
          members.map { member =>
            val (tpe, decoder) = record(check.view(selections, member), s"$path as $member")
            (
              s"as$member",
              TypeRepr.of[Option].appliedTo(tpe),
              '{ Record.member(${ Expr(field.key) }, ${ Expr(member) }, $decoder) }
            )
          }
        }
        else Nil
      val refined                                                                                 = (fields ++ views).foldLeft(TypeRepr.of[Record]) { case (record, (key, tpe, _)) =>
        Refinement(record, key, tpe)
      }
      def pairs(of: List[(String, TypeRepr, Expr[Decoder[?]])]): Expr[List[(String, Decoder[?])]] =
        Expr.ofList(of.map { case (key, _, decoder) => '{ (${ Expr(key) }, $decoder) } })
      (refined, '{ Record.decoder(${ pairs(fields) }, ${ pairs(views) }) })
    }

    def value(field: Check.Field, tpe: GqlType, conditional: Boolean, path: String): (TypeRepr, Expr[Decoder[?]]) =
      tpe match {
        case GqlType.NonNull(of) if !conditional => required(field, of, path)
        case other                               =>
          val (inner, decoder) = required(field, other, path)
          optional(inner, decoder)
      }

    def required(field: Check.Field, tpe: GqlType, path: String): (TypeRepr, Expr[Decoder[?]]) =
      tpe match {
        case GqlType.NonNull(of) => required(field, of, path)
        case GqlType.ListOf(of)  =>
          val (element, decoder) = value(field, of, conditional = false, s"$path[]")
          (TypeRepr.of[List].appliedTo(element), '{ Decoder.decodeList(using $decoder.asInstanceOf[Decoder[Any]]) })
        case GqlType.Named(name) =>
          schema.types.get(name).map(_.kind) match {
            case Some(TypeKind.ObjectType | TypeKind.InterfaceType | TypeKind.UnionType) =>
              record(field.beneath, path)
            case _                                                                       => leaf(field, name)
          }
      }

    val operation = validated.operation
    val root      = check.root(operation).getOrElse(report.errorAndAbort(s"the schema has no ${operation.kind.label} type"))

    val (data, decoder) = record(root, operation.kind.label)
    if (problems.nonEmpty) report.errorAndAbort(problems.distinct.mkString("\n"))

    val variables = MacroSupport.tupleOf(operation.variables.map { variable =>
      TypeRepr
        .of[Tuple3]
        .appliedTo(
          List(
            literal(variable.name),
            literal(Check.render(variable.tpe)),
            ConstantType(BooleanConstant(variable.default.isDefined))
          )
        )
    })

    // built untyped and then given its type, which is what a `transparent inline` caller sees
    val untyped = '{
      new TypedOperation[String, Tuple, Tuple, Any](
        ${ Expr(query) },
        ${ Expr(operation.name) },
        $decoder.asInstanceOf[Decoder[Any]],
        $api.writers
      )
    }
    TypeRepr.of[TypedOperation].appliedTo(List(TypeRepr.of[Sdl], TypeRepr.of[Bound], variables, data)).asType match {
      case '[t] => '{ $untyped.asInstanceOf[t] }.asExprOf[TypedOperation[?, ?, ?, ?]]
    }
  }

  /** `operation(name = value, …)`: each value against the variable it is given for, then the request. */
  def request[Sdl <: String: Type, Bound <: Tuple: Type, Variables <: Tuple: Type, D: Type](
      operation: Expr[TypedOperation[Sdl, Bound, Variables, D]],
      supplied: Expr[Seq[(String, Any)]]
  )(using Quotes): Expr[Request[D]] =
    requestOf[Sdl, Bound, Variables, D](operation, named(supplied))

  /** `operation()`: allowed when no variable must be given a value. */
  def requestWithout[Sdl <: String: Type, Bound <: Tuple: Type, Variables <: Tuple: Type, D: Type](
      operation: Expr[TypedOperation[Sdl, Bound, Variables, D]],
      supplied: Expr[Seq[Any]]
  )(using Quotes): Expr[Request[D]] = {
    import quotes.reflect.*

    supplied match {
      case Varargs(values) if values.nonEmpty =>
        report.errorAndAbort("give an operation's variables by name: operation(name = value, …)")
      case _                                  => ()
    }
    requestOf[Sdl, Bound, Variables, D](operation, Nil)
  }

  private def requestOf[Sdl <: String: Type, Bound <: Tuple: Type, Variables <: Tuple: Type, D: Type](using
      q: Quotes
  )(
      operation: Expr[TypedOperation[Sdl, Bound, Variables, D]],
      values: List[(String, q.reflect.TypeRepr, Expr[Any])]
  ): Expr[Request[D]] = {
    import q.reflect.*

    val schema   = MacroSupport.schema[Sdl]
    val bound    = MacroSupport.boundTypes[Bound].collect {
      case (kind, name, scala) if kind != BindingKind.Field => name -> scala
    }
    val check    = new Check(
      schema,
      ExecutableDocument(Nil, Nil),
      bound.map { case (name, scala) => name -> scala.show(using Printer.TypeReprShortCode) }.toMap
    )
    val declared = declaredVariables[Variables]

    val unknown  = values.map(_._1).filterNot(name => declared.exists(_._1 == name)).map { name =>
      s"the operation declares no variable '$$$name'"
    }
    val problems = unknown ++ declared.flatMap { case (name, tpe, hasDefault) =>
      val shape = values.find(_._1 == name).map(value => MacroSupport.shape(value._2, bound))
      check.input(tpe, hasDefault, shape, s"$$$name")
    }
    if (problems.nonEmpty)
      report.errorAndAbort(problems.mkString("the variables do not fit the operation:\n  ", "\n  ", ""))

    val writer = new Writer[q.type](using q)(schema, bound, '{ $operation.writers })
    val fields = Expr.ofList(values.map { case (name, tpe, value) =>
      val gql = declared.collectFirst { case (`name`, gql, _) => gql }.get
      '{ (${ Expr(name) }, ${ writer.present(gql, tpe, value) }) }
    })
    '{
      new Request[D](
        $operation.document,
        $operation.name,
        // a variable given as `None` has no value, which is what leaving it out of the call means
        () => JsonObject.fromIterable($fields.collect { case (name, Some(json)) => name -> json }),
        $operation.decoder
      )
    }
  }

  /** Writes the code that writes a value as JSON, for an input of the type `gql`. The types were checked first, so here
    * each value fits its input. A bound type is written by its binding, and each other type by what it is.
    */
  private class Writer[Q <: Quotes](using val q: Q)(
      schema: Schema,
      bound: List[(String, q.reflect.TypeRepr)],
      writers: Expr[Map[String, Any => Json]]
  ) {
    import q.reflect.*

    /** The value, or nothing for a `None`: an input that is not given. `null` is sent as null. */
    def present(gql: GqlType, tpe: TypeRepr, value: Expr[Any]): Expr[Option[Json]] = {
      val dealiased = tpe.dealias
      if (dealiased =:= TypeRepr.of[Null]) '{ Some(Json.Null) }
      else if (dealiased <:< TypeRepr.of[Option[Nothing]]) '{ None }
      else if (dealiased <:< TypeRepr.of[Option[Any]] && !isBound(gql, dealiased))
        element(dealiased, TypeRepr.of[Option[Any]].typeSymbol).asType match {
          case '[t] => '{ $value.asInstanceOf[Option[t]].map(held => ${ write(gql, TypeRepr.of[t], 'held) }) }
        }
      else '{ Some(${ write(gql, dealiased, value) }) }
    }

    def write(gql: GqlType, tpe: TypeRepr, value: Expr[Any]): Expr[Json] = {
      val dealiased = tpe.dealias
      gql match {
        case GqlType.NonNull(of)                                                        => write(of, dealiased, value)
        case _ if dealiased =:= TypeRepr.of[Null] || dealiased =:= TypeRepr.of[Nothing] => '{ Json.Null }
        case _ if dealiased <:< TypeRepr.of[Option[Any]] && !isBound(gql, dealiased)    =>
          element(dealiased, TypeRepr.of[Option[Any]].typeSymbol).asType match {
            case '[t] =>
              '{ $value.asInstanceOf[Option[t]].fold(Json.Null)(held => ${ write(gql, TypeRepr.of[t], 'held) }) }
          }
        case GqlType.ListOf(of)                                                         =>
          val inside = collectionElement(dealiased)
          '{ Json.fromValues(TypedOperation.elements($value).map(held => ${ write(of, inside, 'held) })) }
        case GqlType.Named(name)                                                        => named(name, dealiased, value)
      }
    }

    private def isBound(gql: GqlType, tpe: TypeRepr): Boolean =
      bound.exists { case (name, scala) => name == gql.named && tpe <:< scala }

    private def element(tpe: TypeRepr, of: Symbol): TypeRepr  = tpe.baseType(of) match {
      case AppliedType(_, List(inside)) => inside
      case _                            => TypeRepr.of[Nothing]
    }

    private def collectionElement(tpe: TypeRepr): TypeRepr =
      if (tpe <:< TypeRepr.of[Iterable[Any]]) element(tpe, TypeRepr.of[Iterable[Any]].typeSymbol)
      else
        tpe match {
          case AppliedType(_, List(inside)) => inside
          case _                            => TypeRepr.of[Nothing]
        }

    private def named(name: String, tpe: TypeRepr, value: Expr[Any]): Expr[Json] = {
      val symbol = tpe.typeSymbol
      if (bound.exists { case (boundName, scala) => boundName == name && tpe <:< scala })
        '{ $writers(${ Expr(name) })($value) }
      // a value class is written as the value it wraps
      else if (
        symbol.isClassDef && symbol.flags.is(Flags.Case) && tpe <:< TypeRepr.of[AnyVal] && symbol.caseFields.size == 1
      ) {
        val field = symbol.caseFields.head
        tpe.asType match {
          case '[t] => named(name, tpe.memberType(field), Select(value.asExprOf[t].asTerm, field).asExpr)
        }
      } else if (schema.types.get(name).exists(_.kind == TypeKind.InputObjectType)) inputObject(name, tpe, value)
      else scalar(tpe, value)
    }

    /** An input object: the fields that `input(…)` was given, or the fields of a case class, by name. */
    private def inputObject(name: String, tpe: TypeRepr, value: Expr[Any]): Expr[Json] = {
      val declared                                          = schema.types(name).fields.map(field => field.name -> field.tpe).toMap
      val inputSymbol                                       = TypeRepr.of[InputObject[EmptyTuple]].typeSymbol
      def written(spec: TypeRepr): List[(String, TypeRepr)] = spec.dealias match {
        case AppliedType(_, List(AppliedType(_, List(ConstantType(StringConstant(field)), held)), rest)) =>
          (field -> held) :: written(rest)
        case _                                                                                           => Nil
      }
      def alternatives(spec: TypeRepr): List[TypeRepr]      = spec.dealias match {
        case OrType(left, right) => alternatives(left) ++ alternatives(right)
        case other               => List(other)
      }
      val pairs: List[Expr[(String, Option[Json])]]         = tpe.baseType(inputSymbol) match {
        // the input objects of one collection can have different fields: then a field is in some of them
        case AppliedType(_, List(spec)) =>
          val each   = alternatives(spec).map(written)
          val fields = each.flatten.map(_._1).distinct
          fields.map { field =>
            val held   = each.flatMap(_.collect { case (`field`, held) => held }).reduce(OrType(_, _))
            val always = each.forall(_.exists(_._1 == field))
            val values = '{ $value.asInstanceOf[InputObject[?]].values }
            val json   =
              if (always) present(declared(field), held, '{ $values(${ Expr(field) }) })
              else
                '{
                  $values.get(${ Expr(field) }) match {
                    case Some(found) => ${ present(declared(field), held, 'found) }
                    case None        => None
                  }
                }
            '{ (${ Expr(field) }, $json) }
          }
        case _                          =>
          tpe.asType match {
            case '[t] =>
              tpe.typeSymbol.caseFields.map { field =>
                val held = Select(value.asExprOf[t].asTerm, field).asExpr
                '{ (${ Expr(field.name) }, ${ present(declared(field.name), tpe.memberType(field), held) }) }
              }
          }
      }
      '{
        Json.fromJsonObject(
          JsonObject.fromIterable(${ Expr.ofList(pairs) }.collect { case (field, Some(json)) => field -> json })
        )
      }
    }

    /** A built-in scalar or an enum with no binding, by the Scala type of the value. */
    private def scalar(tpe: TypeRepr, value: Expr[Any]): Expr[Json] =
      if (tpe <:< TypeRepr.of[Int]) '{ Json.fromInt($value.asInstanceOf[Int]) }
      else if (tpe <:< TypeRepr.of[Long]) '{ Json.fromLong($value.asInstanceOf[Long]) }
      else if (tpe <:< TypeRepr.of[BigInt]) '{ Json.fromBigInt($value.asInstanceOf[BigInt]) }
      else if (tpe <:< TypeRepr.of[Double]) '{ Json.fromDoubleOrNull($value.asInstanceOf[Double]) }
      else if (tpe <:< TypeRepr.of[Float]) '{ Json.fromFloatOrNull($value.asInstanceOf[Float]) }
      else if (tpe <:< TypeRepr.of[BigDecimal]) '{ Json.fromBigDecimal($value.asInstanceOf[BigDecimal]) }
      else if (tpe <:< TypeRepr.of[Boolean]) '{ Json.fromBoolean($value.asInstanceOf[Boolean]) }
      else if (tpe <:< TypeRepr.of[String]) '{ Json.fromString($value.asInstanceOf[String]) }
      else report.errorAndAbort(s"no way to write a ${tpe.show} as JSON")
  }

  /** `input(name = value, …)`: an [[InputObject]] whose type records each field and the type of its value. */
  def input(fields: Expr[Seq[(String, Any)]])(using Quotes): Expr[InputObject[?]] = {
    import quotes.reflect.*

    val values = named(fields)
    val spec   = MacroSupport.tupleOf(values.map { case (name, tpe, _) =>
      TypeRepr.of[Tuple2].appliedTo(List(ConstantType(StringConstant(name)), tpe))
    })
    val pairs  = Expr.ofList(values.map { case (name, _, value) => '{ (${ Expr(name) }, $value) } })

    TypeRepr.of[InputObject].appliedTo(spec).asType match {
      case '[t] => '{ InputObject.of[Tuple]($pairs).asInstanceOf[t] }.asExprOf[InputObject[?]]
    }
  }

  /** Named arguments as `(name, the value's own type, the value)`. */
  private def named(using
      q: Quotes
  )(supplied: Expr[Seq[(String, Any)]]): List[(String, q.reflect.TypeRepr, Expr[Any])] = {
    import q.reflect.*

    val pairs = supplied match {
      case Varargs(pairs) => pairs.toList
      case _              => report.errorAndAbort("give each value by name: name = value")
    }
    pairs.map {
      case '{ ($name: String, $value: Any) } =>
        val key = name.value.filter(_.nonEmpty).getOrElse(report.errorAndAbort("give each value by name: name = value"))
        // the pair is typed `(String, Any)`, so the value's own type is read off its tree; a literal keeps its type,
        // which is how `"DOG"` is checked against an enum
        val tpe = unascribed(value.asTerm).tpe.widenTermRefByName
        (key, tpe, value)
      case other                             =>
        report.errorAndAbort(s"give each value by name: name = value (found ${other.show})")
    }
  }

  private def unascribed(using q: Quotes)(term: q.reflect.Term): q.reflect.Term = {
    import q.reflect.*
    term match {
      case Inlined(_, Nil, inner) => unascribed(inner)
      case Typed(inner, _)        => unascribed(inner)
      case other                  => other
    }
  }

  private def declaredVariables[V <: Tuple: Type](using Quotes): List[(String, GqlType, Boolean)] = {
    import quotes.reflect.*

    def each(tpe: TypeRepr): List[(String, GqlType, Boolean)] = tpe.dealias match {
      case AppliedType(_, List(AppliedType(_, List(name, declared, default)), rest)) =>
        (name.dealias, declared.dealias, default.dealias) match {
          case (
                ConstantType(StringConstant(variable)),
                ConstantType(StringConstant(gql)),
                ConstantType(BooleanConstant(hasDefault))
              ) =>
            (variable, Check.parse(gql), hasDefault) :: each(rest)
          case _ => each(rest)
        }
      case _                                                                         => Nil
    }

    each(TypeRepr.of[V])
  }
}
