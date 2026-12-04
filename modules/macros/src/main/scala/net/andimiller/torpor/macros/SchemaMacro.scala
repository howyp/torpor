package net.andimiller.torpor.macros

import io.circe.Json
import net.andimiller.torpor.core.{
  ArgumentShape,
  Arguments,
  Binding,
  Bindings,
  FieldCoordinate,
  Sdl,
  ServerBinding,
  TypeBinding
}
import net.andimiller.torpor.schema.{Schema, SdlFragment, TypeDef as SdlTypeDef, TypeKind, TypeRef as SdlType}

import scala.quoted.*

/** Makes a fragment of SDL. The compiler parses and checks the text of the definition.
  *
  * {{{
  * val pets   = schema.definition("""type Pet { id: ID! } extend type Query { pets: [Pet!]! }""")
  * val common = schema.binds(Binding.scalar["Date", LocalDate]).definition("""scalar Date""")
  * val owners = schema.uses(pets, common).definition("""extend type Pet { born: Date }""")
  * }}}
  */
val schema: SchemaBuilder[EmptyTuple, EmptyTuple] = SchemaMacro.builder(Nil, Nil)

/** A fragment before it has its SDL. `Used` and `Bound` are the types of the fragments that it uses and of its
  * bindings: the macro reads them when the definition is given.
  */
final class SchemaBuilder[Used, Bound] private[macros] (
    /** Not part of the API: the generated code reads it. */
    val usedFragments: List[Sdl[?]],
    /** Not part of the API: the generated code reads it. */
    val ownBindings: List[TypeBinding[?, ?]]
) {

  /** Other fragments that this one uses. They add no SDL. They make their enums and input objects known here, so that
    * an argument of such a type is typed. They do not bring their bindings: give those with `binds`.
    */
  transparent inline def uses(inline fragments: Sdl[?]*): SchemaBuilder[?, Bound] =
    ${ SchemaMacro.uses[Used, Bound]('this, 'fragments) }

  /** The bindings of the application: a `Bindings` value, or each `Binding` and `ServerBinding`. A fragment can take a
    * binding for a type that it does not declare, so each fragment of an application takes the same `Bindings`.
    */
  transparent inline def binds(
      inline bindings: (Binding[?, ?] | ServerBinding[?, ?] | Bindings[?])*
  ): SchemaBuilder[Used, ?] =
    ${ SchemaMacro.binds[Used, Bound]('this, 'bindings) }

  /** The SDL of the fragment: a string literal, or a string literal with `.stripMargin`. */
  transparent inline def definition(inline text: String): Sdl[?] =
    ${ SchemaMacro.define[Used, Bound]('this, 'text) }
}

/** The type of a fragment carries:
  *
  *   - the SDL text, so that the macro that composes sources can merge the fragments;
  *   - a member for each object type, with a member for each field. A field's type names its parent type, its name, its
  *     arguments and the type it returns, and has `Args`, the type of its arguments;
  *   - a type for each object type, which is the type of its member;
  *   - a type for each input object and each enum, as the arguments read them;
  *   - the Scala type of each binding, for a fragment that uses this one.
  */
object SchemaMacro {

  /** Not part of the API: the type of a binding that `binds` took from the value with the name `Origin`. */
  sealed trait Taken[T, Origin <: String]

  /** Called by code that the macros generate; not part of the API. */
  def builder[Used, Bound](
      used: List[Sdl[?]],
      bindings: List[TypeBinding[?, ?]]
  ): SchemaBuilder[Used, Bound] = new SchemaBuilder[Used, Bound](used, bindings)

  /** Called by code that the macros generate; not part of the API. */
  def flatten(items: List[Any]): List[TypeBinding[?, ?]] = items.flatMap(Bindings.flatten)

  private def elements(using Quotes)(tuple: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] = {
    import quotes.reflect.*
    tuple.dealias.asType match {
      case '[EmptyTuple] => Nil
      case '[h *: t]     => TypeRepr.of[h] :: elements(TypeRepr.of[t])
      case _             => report.errorAndAbort(s"not the type of a list of fragments or bindings: ${tuple.show}")
    }
  }

  private def tupleOf(using Quotes)(types: List[quotes.reflect.TypeRepr]): quotes.reflect.TypeRepr = {
    import quotes.reflect.*
    types.foldRight(TypeRepr.of[EmptyTuple])((head, tail) => TypeRepr.of[*:].appliedTo(List(head, tail)))
  }

  def uses[Used: Type, Bound: Type](
      self: Expr[SchemaBuilder[Used, Bound]],
      fragments: Expr[Seq[Sdl[?]]]
  )(using Quotes): Expr[SchemaBuilder[?, Bound]] = {
    import quotes.reflect.*
    val items = fragments match {
      case Varargs(items) => items.toList
      case _              => report.errorAndAbort("give the fragments one by one", fragments)
    }
    tupleOf(elements(TypeRepr.of[Used]) ++ items.map(_.asTerm.tpe.widen)).asType match {
      case '[used] =>
        '{ SchemaMacro.builder[used, Bound]($self.usedFragments ++ List(${ Varargs(items) }*), $self.ownBindings) }
    }
  }

  def binds[Used: Type, Bound: Type](
      self: Expr[SchemaBuilder[Used, Bound]],
      bindings: Expr[Seq[Binding[?, ?] | ServerBinding[?, ?] | Bindings[?]]]
  )(using Quotes): Expr[SchemaBuilder[Used, ?]] = {
    import quotes.reflect.*
    val items                          = bindings match {
      case Varargs(items) => items.toList
      case _              => report.errorAndAbort("give the bindings one by one", bindings)
    }
    // The type of the fragment says which value each binding came from, so that the composition of sources can see
    // that two fragments took the same one. A value that has one place in the program, such as a `val` of an object,
    // is known by its name: that works for a private value too. Each other stable value is known by its singleton
    // type, where the type of the fragment can name it.
    def static(owner: Symbol): Boolean =
      owner.isNoSymbol || owner.isPackageDef ||
        (owner.isClassDef && owner.flags.is(Flags.Module) && static(owner.maybeOwner))
    def typeOf(item: Term): TypeRepr = {
      val symbol  = item.tpe.termSymbol
      val flags   = symbol.flags
      // a member of a class or an object. A parameter or a local value does not live outside its method
      val stable  = item.tpe.isSingleton && symbol.exists && symbol.maybeOwner.isClassDef &&
        !flags.is(Flags.Mutable) && (symbol.isValDef || flags.is(Flags.Module))
      val visible = !flags.is(Flags.Private) && !flags.is(Flags.PrivateLocal) && !flags.is(Flags.Protected) &&
        symbol.privateWithin.isEmpty
      if (stable && static(symbol.maybeOwner))
        TypeRepr.of[Taken].appliedTo(List(item.tpe.widen, ConstantType(StringConstant(symbol.fullName))))
      else if (stable && visible) item.tpe
      else item.tpe.widen
    }
    tupleOf(elements(TypeRepr.of[Bound]) ++ items.map(item => typeOf(item.asTerm))).asType match {
      case '[bound] =>
        '{
          SchemaMacro.builder[Used, bound](
            $self.usedFragments,
            $self.ownBindings ++ SchemaMacro.flatten(List(${ Varargs(items) }*))
          )
        }
    }
  }

  def define[Used: Type, Bound: Type](
      self: Expr[SchemaBuilder[Used, Bound]],
      text: Expr[String]
  )(using Quotes): Expr[Sdl[?]] = {
    import quotes.reflect.*

    // The text is read as it is written. A `|` at the start of a line is part of the SDL, such as the first member of
    // a union, so the margin is removed only where the text asks for it with `.stripMargin`.
    val sdl = text match {
      case '{ scala.Predef.augmentString(${ Expr(literal) }).stripMargin } => literal.stripMargin
      case Expr(literal)                                                   => literal
      case _                                                               =>
        report.errorAndAbort(
          "the definition of a fragment must be a string literal, or a string literal with .stripMargin",
          text
        )
    }

    def literal(value: String): TypeRepr = ConstantType(StringConstant(value))

    /** The type members that a refined type has, by name. */
    def typeMembers(tpe: TypeRepr): List[(String, TypeRepr)] = tpe.dealias match {
      case Refinement(parent, name, TypeBounds(_, high)) => (name, high) :: typeMembers(parent)
      case Refinement(parent, _, _)                      => typeMembers(parent)
      case AndType(left, right)                          => typeMembers(left) ++ typeMembers(right)
      case _                                             => Nil
    }

    enum Kind { case Scalar, Enumeration, Input, Result }
    // `origin` is the stable value that the binding came from, where it came from one
    final case class Own(name: String, scala: TypeRepr, kind: Kind, origin: Option[TypeRepr])
    final case class UsedFragment(types: List[SdlTypeDef])

    val errors = List.newBuilder[String]

    val used = elements(TypeRepr.of[Used]).map { tpe =>
      tpe.baseType(TypeRepr.of[Sdl].typeSymbol) match {
        case AppliedType(_, List(ConstantType(StringConstant(other)))) =>
          val types = Schema.definitions(SdlFragment("<other>", other)).toOption.toList.flatten
          UsedFragment(types)
        case _                                                         =>
          report.errorAndAbort(
            s"the type of a fragment in uses(…) does not have its SDL: ${tpe.show}. Give the fragment itself, with " +
              "the type that the compiler gave it",
            text
          )
      }
    }

    /** Each binding in what `binds` got: a `Binding`, or the bindings of a `Bindings`. */
    def bindingTypes(tpe: TypeRepr): List[TypeRepr] =
      if (tpe <:< TypeRepr.of[TypeBinding[?, ?]]) List(tpe)
      else
        tpe.baseType(TypeRepr.of[Bindings].typeSymbol) match {
          case AppliedType(_, List(inside)) => groupTypes(inside)
          case _                            => report.errorAndAbort(s"not a binding: ${tpe.show}", text)
        }
    def groupTypes(tpe: TypeRepr): List[TypeRepr]   = tpe.dealias.asType match {
      case '[EmptyTuple] => Nil
      case '[h *: t]     => bindingTypes(TypeRepr.of[h]) ++ groupTypes(TypeRepr.of[t])
      case _             => bindingTypes(tpe)
    }

    // each binding, with the stable value that `binds` got it from: the `Binding`, or the `Bindings` that has it
    val taken = elements(TypeRepr.of[Bound]).flatMap {
      case AppliedType(marker, List(inside, origin)) if marker.typeSymbol == TypeRepr.of[Taken].typeSymbol =>
        bindingTypes(inside).map(_ -> Some(origin))
      case element                                                                                         =>
        val origin = Option.when(element.isSingleton && element.termSymbol.exists)(element)
        bindingTypes(element).map(_ -> origin)
    }

    val supplied = taken.map { case (tpe, origin) =>
      tpe.baseType(TypeRepr.of[TypeBinding].typeSymbol) match {
        case AppliedType(_, List(ConstantType(StringConstant(name)), scala)) =>
          val kind =
            if (tpe <:< TypeRepr.of[Binding.Enumeration[?, ?]]) Kind.Enumeration
            else if (tpe <:< TypeRepr.of[ServerBinding.Input[?, ?]]) Kind.Input
            else if (tpe <:< TypeRepr.of[ServerBinding.Result[?, ?]]) Kind.Result
            else Kind.Scalar
          Own(name, scala, kind, origin)
        case _                                                               =>
          report.errorAndAbort(
            s"the name of a binding must be a string literal, such as Binding.scalar[\"Date\", …]; got ${tpe.show}",
            text
          )
      }
    }

    // A result binding says what a result field of a built-in scalar can be. It does not change an argument, so it
    // is not one of the bindings that type the arguments.
    val (results, own) = supplied.partition(_.kind == Kind.Result)
    val builtinScalars = Set("Int", "Float", "String", "Boolean", "ID")
    results.foreach { result =>
      if (!builtinScalars(result.name))
        errors += s"ServerBinding.result is for a built-in scalar: Int, Float, String, Boolean or ID. For ${result.name}, " +
          "give Binding.scalar or Binding.enumeration"
    }
    val resultKeys     = results.map(result => ServerBinding.Result.keyOf(result.name, result.scala) -> result.scala)
    val resultOrigins  =
      results.flatMap(result => result.origin.map(ServerBinding.Result.keyOf(result.name, result.scala) -> _))
    resultKeys.groupBy(_._1).foreach { case (key, same) =>
      if (same.size > 1) errors += s"the result binding $key is given ${same.size} times; give it one time"
    }

    val fragment                                                                                            = SdlFragment("<schema>", sdl)
    def orAbort[A](result: Either[cats.data.NonEmptyChain[net.andimiller.torpor.schema.SchemaError], A]): A =
      result match {
        case Left(problems) => report.errorAndAbort(problems.toChain.toList.map(_.render).mkString("\n"), text)
        case Right(value)   => value
      }
    val declared                                                                                            = orAbort(Schema.declarations(fragment))
    val defined                                                                                             = orAbort(Schema.definitions(fragment)).groupBy(_.name).view.mapValues(_.head).toMap
    val required                                                                                            = orAbort(Schema.required(fragment)).toSet
    val external                                                                                            = used.flatMap(_.types).groupBy(_.name).view.mapValues(_.head).toMap
    // what this fragment declares comes first, so that it wins over another fragment's type of the same name
    val byName                                                                                              = (declared ++ used.flatMap(_.types)).groupBy(_.name).view.mapValues(_.head).toMap

    // ---- a fragment checks each binding against a type that it can see: its own, or one of a fragment that it uses.
    // A binding for a type that it cannot see is not checked here: the fragment that declares the type checks it.

    own.groupBy(_.name).foreach { case (name, bindings) =>
      if (bindings.size > 1) errors += s"$name has ${bindings.size} bindings; give one"
    }
    own.foreach { binding =>
      val name = binding.name
      (byName.get(name), binding.kind) match {
        case (None, _)                                                       => ()
        case (Some(tpe), Kind.Scalar) if tpe.kind == TypeKind.ScalarType     => ()
        case (Some(tpe), Kind.Scalar) if tpe.kind == TypeKind.EnumType       => ()
        case (Some(tpe), Kind.Input) if tpe.kind == TypeKind.InputObjectType => ()
        case (Some(tpe), Kind.Enumeration) if tpe.kind == TypeKind.EnumType  =>
          val cases  = binding.scala.typeSymbol.children.map(_.name).toSet
          val values = tpe.enumValues.map(_.name).toSet
          if (cases != values) {
            val missing = (values -- cases).toList.sorted
            val extra   = (cases -- values).toList.sorted
            errors += s"the cases of ${binding.scala.typeSymbol.name} are not the values of the SDL enum $name" +
              (if (missing.nonEmpty) s"; no case for ${missing.mkString(", ")}" else "") +
              (if (extra.nonEmpty) s"; no SDL value for ${extra.mkString(", ")}" else "")
          }
        case (Some(tpe), kind)                                               =>
          val wanted = kind match {
            case Kind.Scalar      => "Binding.scalar is for a scalar or an enum"
            case Kind.Enumeration => "Binding.enumeration is for an enum"
            case Kind.Input       => "ServerBinding.input is for an input object"
            case Kind.Result      => "ServerBinding.result is for a built-in scalar"
          }
          errors += s"$name is a ${tpe.kind.label}, and $wanted"
      }
    }
    defined.values.toList.sortBy(_.name).foreach { tpe =>
      if (tpe.kind == TypeKind.ScalarType && !own.exists(_.name == tpe.name))
        errors += s"the scalar ${tpe.name} has no binding. Give Binding.scalar[\"${tpe.name}\", A] for its Scala type A; " +
          s"for JSON as it is, A is io.circe.Json"
    }

    val bound: Map[String, TypeRepr] = own.map(binding => binding.name -> binding.scala).toMap

    /** One argument type, twice: as code reads it, and as the fragment reads it from the plan. */
    final case class Typed(scala: TypeRepr, shape: ArgumentShape) {
      def in(wrapper: TypeRepr, wrap: ArgumentShape => ArgumentShape): Typed =
        Typed(wrapper.appliedTo(scala), wrap(shape))
    }

    /** The types of the field that is read now, which no known fragment declares. */
    var unknown = Set.empty[String]

    /** The scalars of the field that is read now, which a used fragment declares and nothing here binds. */
    var unbound = Set.empty[String]

    // nullable is `Option`, a list is `List`; `seen` stops an input type that refers to itself
    def value(ref: SdlType, seen: Set[String]): Typed = ref match {
      case SdlType.NonNull(of) => nonNull(of, seen)
      case other               => nonNull(other, seen).in(TypeRepr.of[Option], ArgumentShape.Optional(_))
    }

    def nonNull(ref: SdlType, seen: Set[String]): Typed = ref match {
      case SdlType.NonNull(of) => nonNull(of, seen)
      case SdlType.ListOf(of)  => value(of, seen).in(TypeRepr.of[List], ArgumentShape.Many(_))
      case SdlType.Named(name) => named(name, seen)
    }

    def named(name: String, seen: Set[String]): Typed = name match {
      case "Int"     => Typed(TypeRepr.of[Int], ArgumentShape.IntShape)
      case "Float"   => Typed(TypeRepr.of[Double], ArgumentShape.FloatShape)
      case "String"  => Typed(TypeRepr.of[String], ArgumentShape.StringShape)
      case "Boolean" => Typed(TypeRepr.of[Boolean], ArgumentShape.BooleanShape)
      case "ID"      =>
        bound
          .get(name)
          .fold(Typed(TypeRepr.of[String], ArgumentShape.StringShape))(Typed(_, ArgumentShape.Bound(name)))
      case _         =>
        // a binding wins: with one, an enum is a Scala type and not a union of literals
        bound.get(name).map(Typed(_, ArgumentShape.Bound(name))).getOrElse {
          byName.get(name) match {
            case Some(tpe) if tpe.kind == TypeKind.EnumType && tpe.enumValues.nonEmpty =>
              val values = tpe.enumValues.map(_.name)
              Typed(values.map(literal).reduce(OrType(_, _)), ArgumentShape.OneOf(values.toSet))
            case Some(tpe) if tpe.kind == TypeKind.InputObjectType && !seen(name)      => inputObject(tpe, seen)
            // the part of an input object that refers to itself
            case Some(tpe) if tpe.kind == TypeKind.InputObjectType                     =>
              Typed(TypeRepr.of[Json], ArgumentShape.Raw)
            case found                                                                 =>
              if (found.exists(_.kind == TypeKind.ScalarType)) unbound += name else unknown += name
              Typed(TypeRepr.of[Arguments.Unknown].appliedTo(literal(name)), ArgumentShape.Unknown(name))
          }
        }
    }

    /** A field with a default is never absent, because the planner fills the default in. So a non-null field with a
      * default is not an `Option`. A nullable field is an `Option` with or without a default: a query can send null.
      */
    def record(fields: List[(String, SdlType)], seen: Set[String]): Typed = {
      val typed = fields.map { case (name, tpe) => name -> value(tpe, seen) }
      Typed(
        typed.foldLeft(TypeRepr.of[Arguments]) { case (record, (name, field)) =>
          Refinement(record, name, field.scala)
        },
        ArgumentShape.Record(typed.map { case (name, field) => name -> field.shape })
      )
    }

    def inputObject(tpe: SdlTypeDef, seen: Set[String]): Typed =
      record(tpe.fields.map(field => field.name -> field.tpe), seen + tpe.name)

    val start                                                  = TypeRepr.of[Sdl].appliedTo(literal(sdl))

    // val Query: TypeFields { val character: Of["Query", "character", Args, "Character"] { type Args = … } }
    // type Query = the type of that member
    val shapes      = List.newBuilder[(String, String, ArgumentShape)]
    val objectTypes = declared
      .filter(tpe => tpe.kind == TypeKind.ObjectType || tpe.kind == TypeKind.InterfaceType)
      .groupBy(_.name)
      .toList
      .sortBy(_._1)
    val withObjects = objectTypes.foldLeft(start) { case (refined, (parent, definitions)) =>
      val fields  = definitions.flatMap(_.fields).distinctBy(_.name).sortBy(_.name)
      val members = fields.foldLeft(TypeRepr.of[Sdl.TypeFields]) { (inner, field) =>
        unknown = Set.empty
        unbound = Set.empty
        val args       = record(field.args.map(arg => arg.name -> arg.tpe), Set.empty)
        // a field that this fragment must resolve cannot have an argument of a type that it does not know
        if (required(s"$parent.${field.name}")) {
          unbound.toList.sorted.foreach { name =>
            errors += s"$parent.${field.name} has an argument of the scalar $name, which has no binding in this " +
              s"fragment. Give its binding in schema.binds(…)"
          }
          unknown.toList.sorted.foreach { name =>
            errors += s"$parent.${field.name} has an argument of the type $name, which this fragment does not know. " +
              s"For a scalar, give its binding in schema.binds(…). For an enum or an input object, name the fragment " +
              s"that declares it in schema.uses(…)"
          }
        }
        shapes += ((parent, field.name, args.shape))
        val coordinate = TypeRepr
          .of[FieldCoordinate.Of]
          .appliedTo(List(literal(parent), literal(field.name), args.scala, literal(field.tpe.named)))
        Refinement(inner, field.name, Refinement(coordinate, "Args", TypeBounds(args.scala, args.scala)))
      }
      Refinement(Refinement(refined, parent, members), parent, TypeBounds(members, members))
    }

    // type Range = …; type Colour = …: every input object and enum that this fragment or a fragment it
    // uses declares, as the arguments read it
    val inputs     = byName.values.toList
      .filter(tpe => tpe.kind == TypeKind.InputObjectType || tpe.kind == TypeKind.EnumType)
      .sortBy(_.name)
    val withInputs = inputs.foldLeft(withObjects) { (refined, tpe) =>
      val scala = named(tpe.name, Set.empty).scala
      Refinement(refined, tpe.name, TypeBounds(scala, scala))
    }

    // the Scala type of each binding, for a fragment that uses this one
    val withBound   = bound.toList.sortBy(_._1).foldLeft(withInputs) { case (inner, (name, scala)) =>
      Refinement(inner, Sdl.BoundPrefix + name, TypeBounds(scala, scala))
    }
    val withResults = resultKeys.distinctBy(_._1).sortBy(_._1).foldLeft(withBound) { case (inner, (key, scala)) =>
      Refinement(inner, Sdl.ResultPrefix + key, TypeBounds(scala, scala))
    }
    // the value that each binding came from, for the macro that composes sources
    // a binding of `ID` is for the arguments of its fragment only, so no other fragment has to agree with it
    val origins     = own.filterNot(_.name == "ID").flatMap(binding => binding.origin.map(binding.name -> _)) ++
      resultOrigins
    val refined     = origins.distinctBy(_._1).sortBy(_._1).foldLeft(withResults) { case (inner, (key, origin)) =>
      Refinement(inner, Sdl.OriginPrefix + key, TypeBounds(origin, origin))
    }

    errors.result() match {
      case Nil      => ()
      case problems => report.errorAndAbort(problems.mkString("\n"), text)
    }

    // The shapes go into the generated code as one string. The generated code cannot name `ArgumentShape`, which
    // only Torpor can see.
    val arguments = ArgumentShape.encode(shapes.result().map { case (parent, field, shape) =>
      FieldCoordinate(parent, field) -> shape
    })
    refined.asType match {
      case '[r] =>
        '{
          SchemaMacro
            .fragment(${ Expr(sdl) }, ${ Expr(arguments) }, $self.usedFragments, $self.ownBindings)
            .asInstanceOf[r & Sdl[?]]
        }
    }
  }

  /** Called by code that the macro generates; not part of the API. */
  def fragment(
      text: String,
      arguments: String,
      used: List[Sdl[?]],
      own: List[TypeBinding[?, ?]]
  ): Sdl[String] =
    new Sdl[String](
      text,
      ArgumentShape.decode(arguments),
      own.map(binding => binding.key -> binding).toMap
    )
}
