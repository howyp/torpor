package net.andimiller.torpor.source

import cats.effect.Concurrent
import io.circe.{Decoder, Encoder, Json}
import net.andimiller.torpor.core.{
  Binding,
  TypeBinding,
  FieldAccess,
  FieldCoordinate,
  ObjectAccess,
  ObjectType,
  Sdl,
  SnapshotCodec
}
import net.andimiller.torpor.schema.{Schema, SdlFragment, TypeDef as SdlTypeDef, TypeKind, TypeRef as SdlRef}

import scala.collection.mutable
import scala.quoted.*

object ComposeMacro {

  def plain[F[_]: Type](
      sources: Expr[Matchable],
      objectTypes: Expr[Tuple | ObjectType[?, ?] | ObjectType.SealedTrait[?, ?]],
      concurrent: Expr[Concurrent[F]]
  )(using Quotes): Expr[Torpor[F]] = {
    '{
      val all      = Source.all[F]($sources)
      val bindings = ComposeMacro.bindings(all)
      ${
        val (objects, leaves, _) = checked[F](sources, objectTypes, 'bindings, isDurable = false)
        '{ Torpor.build[F](all, $objects, $leaves)(using $concurrent) }
      }
    }
  }

  def durable[F[_]: Type](
      sources: Expr[Matchable],
      objectTypes: Expr[Tuple | ObjectType[?, ?] | ObjectType.SealedTrait[?, ?]],
      concurrent: Expr[Concurrent[F]]
  )(using Quotes): Expr[DurableTorpor[F]] = {
    '{
      val all      = Source.all[F]($sources)
      val bindings = ComposeMacro.bindings(all)
      ${
        val (objects, leaves, codecs) = checked[F](sources, objectTypes, 'bindings, isDurable = true)
        '{ Torpor.buildDurable[F](all, $objects, $leaves, $codecs)(using $concurrent) }
      }
    }
  }

  /** Called by code that the macro generates; not part of the API. The bindings of every fragment. A binding of `ID` is
    * for the arguments of its fragment only, so it is not here.
    */
  def bindings[F[_]](sources: List[Source[F, ?, ?, ?]]): Map[String, TypeBinding[?, ?]] = {
    val supplied =
      sources.flatMap(source => source.fragment.bindings.toList.map(source.id -> _)).filterNot(_._2._1 == "ID")
    // The compiler checked that the sources that bind one SDL type took the same binding value, so each entry of a
    // name is the same binding.
    supplied.map(_._2).toMap
  }

  /** Called by code that the macro generates; not part of the API. How the binding of an SDL type writes a value. */
  def writer(bindings: Map[String, TypeBinding[?, ?]], name: String): Any => Json =
    bindings(name).write.asInstanceOf[Any => Json]

  /** Checks the sources, and gives the accessors, the leaf encoders and the snapshot codecs. Aborts if a check fails.
    */
  private def checked[F[_]: Type](
      sources: Expr[Matchable],
      objectTypes: Expr[Tuple | ObjectType[?, ?] | ObjectType.SealedTrait[?, ?]],
      bindings: Expr[Map[String, TypeBinding[?, ?]]],
      isDurable: Boolean
  )(using Quotes): (
      Expr[Map[(String, Class[?]), ObjectAccess]],
      Expr[Map[FieldCoordinate, Any => Json]],
      Expr[Map[(String, FieldCoordinate), SnapshotCodec]]
  ) = {
    import quotes.reflect.*

    val started = System.nanoTime()
    val errors  = mutable.ListBuffer.empty[String]

    extension (tpe: TypeRepr) def name: String = tpe.show(using Printer.TypeReprShortCode)

    def elements(tuple: TypeRepr): List[TypeRepr] = tuple.dealias.asType match {
      case '[EmptyTuple] => Nil
      case '[h *: t]     => TypeRepr.of[h] :: elements(TypeRepr.of[t])
      case _             => List(tuple)
    }

    def literal(tpe: TypeRepr): String = tpe.dealias match {
      case ConstantType(StringConstant(s)) => s
      case other                           => report.errorAndAbort(s"expected a literal string type, found ${other.show}")
    }

    // ---- 0. the object types, from the type of the value that the composition took after the sources ----

    /** Each object type and sealed trait in a value: the value itself, or each element of a tuple, also nested. */
    def objectTypeValues(tpe: TypeRepr): List[TypeRepr] =
      if (tpe <:< TypeRepr.of[ObjectType[?, ?]] || tpe <:< TypeRepr.of[ObjectType.SealedTrait[?, ?]]) List(tpe)
      else if (tpe <:< TypeRepr.of[Tuple]) elements(tpe).flatMap(objectTypeValues)
      else {
        errors += s"the composition takes ObjectType[…] and ObjectType.sealedTrait[…] after the sources, or a tuple " +
          s"of them, and ${tpe.name} is not one"
        Nil
      }

    /** Each `ObjectType`: the SDL object type, and the Scala class that is that type. */
    val explicitObjects = mutable.ListBuffer.empty[(String, TypeRepr)]

    /** Each `ObjectType.sealedTrait`: the SDL union or interface, and the sealed type. */
    val sealedTraits = mutable.ListBuffer.empty[(String, TypeRepr)]

    objectTypeValues(objectTypes.asTerm.tpe.widen).foreach { tpe =>
      val isObject = tpe <:< TypeRepr.of[ObjectType[?, ?]]
      val owner    = if (isObject) TypeRepr.of[ObjectType].typeSymbol else TypeRepr.of[ObjectType.SealedTrait].typeSymbol
      tpe.baseType(owner) match {
        case AppliedType(_, List(ConstantType(StringConstant(name)), scala)) =>
          (if (isObject) explicitObjects else sealedTraits) += (name -> scala.dealias)
        case _                                                               =>
          errors += s"the name of the SDL type must be a string literal, in ${tpe.name}"
      }
    }
    explicitObjects.toList.groupBy { case (name, cls) => (name, cls.show) }.foreach { case ((name, cls), same) =>
      if (same.size > 1) errors += s"the class $cls is given ${same.size} times as the SDL type $name; give it one time"
    }

    // ---- 1. read the sources from their types ----

    final case class Produced(source: String, graphql: String, scala: TypeRepr, parent: String, field: String) {
      def at: String = s"$parent.$field ($source)"
    }
    final case class Consumed(source: String, scala: TypeRepr, parent: String, field: String)                  {
      def at: String = s"$parent.$field ($source)"
    }

    val sourceSymbol = TypeRepr.of[Source].typeSymbol

    /** The type members that a refined type has, by name. */
    def typeMembers(tpe: TypeRepr): List[(String, TypeRepr)] = tpe.dealias match {
      case Refinement(parent, name, TypeBounds(_, high)) => (name, high) :: typeMembers(parent)
      case Refinement(parent, _, _)                      => typeMembers(parent)
      case AndType(left, right)                          => typeMembers(left) ++ typeMembers(right)
      case _                                             => Nil
    }

    // the Scala type of each binding, from the type of each fragment. A binding of `ID` is for the arguments of its
    // fragment only, so it is not here.
    val boundTypes  = mutable.Map.empty[String, TypeRepr]
    // each result binding, by its key: the built-in scalar, and the Scala type that a result field of it can have
    val resultTypes = mutable.LinkedHashMap.empty[String, (String, TypeRepr)]
    val boundBy     = mutable.ListBuffer.empty[(String, String, TypeRepr)]
    // each binding that a source has, and the stable value that it came from, where it came from one
    val suppliedBy  = mutable.ListBuffer.empty[(String, String)]
    val origins     = mutable.Map.empty[(String, String), TypeRepr]
    val sourceTypes = elements(sources.asTerm.tpe.widen).map { tpe =>
      tpe.baseType(sourceSymbol) match {
        case AppliedType(_, List(_, id, fragment, facts)) =>
          val text = fragment.baseType(TypeRepr.of[Sdl].typeSymbol) match {
            case AppliedType(_, List(text)) => literal(text)
            case _                          => report.errorAndAbort(s"not the type of a fragment: ${fragment.show}")
          }
          typeMembers(fragment).foreach { case (name, scala) =>
            if (name.startsWith(Sdl.OriginPrefix)) {
              origins((literal(id), name.stripPrefix(Sdl.OriginPrefix))) = scala
            } else if (name.startsWith(Sdl.ResultPrefix)) {
              val key = name.stripPrefix(Sdl.ResultPrefix)
              resultTypes(key) = (key.takeWhile(_ != ' '), scala)
              suppliedBy += ((literal(id), key))
            } else if (name.startsWith(Sdl.BoundPrefix) && name != Sdl.BoundPrefix + "ID") {
              boundTypes(name.stripPrefix(Sdl.BoundPrefix)) = scala
              boundBy += ((literal(id), name.stripPrefix(Sdl.BoundPrefix), scala))
              suppliedBy += ((literal(id), name.stripPrefix(Sdl.BoundPrefix)))
            }
          }
          (literal(id), text, elements(facts))
        case _                                            => report.errorAndAbort(s"not a source: ${tpe.show}")
      }
    }

    // The sources of one server must agree on the binding of each SDL type.
    boundBy.toList.groupBy(_._2).toList.sortBy(_._1).foreach { case (name, bindings) =>
      val distinct = bindings.foldLeft(List.empty[(String, TypeRepr)]) { case (seen, (source, _, scala)) =>
        if (seen.exists(_._2 =:= scala)) seen else seen :+ (source -> scala)
      }
      if (distinct.size > 1)
        errors += distinct
          .map { case (source, scala) => s"source '$source' binds it to ${scala.name}" }
          .mkString(
            s"the SDL type $name has more than one binding: ",
            ", and ",
            ". Give each fragment the same Bindings"
          )
    }

    // The Scala types can agree where the codecs differ, and the compiler cannot compare two codecs. It can see that
    // two fragments took the same value, so the sources that bind one SDL type must take one value.
    suppliedBy.toList.distinct.groupBy(_._2).toList.sortBy(_._1).foreach { case (name, sources) =>
      val from = sources.map { case (source, _) => source -> origins.get(source -> name) }
      val same = from.forall { case (_, origin) => origin.exists(value => from.head._2.exists(_ =:= value)) }
      if (sources.size > 1 && !same)
        errors += s"the sources ${sources.map(source => s"'${source._1}'").mkString(" and ")} do not take the same " +
          s"binding value for the SDL type $name. Make one Bindings value as a val, and give that val to each " +
          "fragment with schema.binds(…)"
    }

    val produced = sourceTypes.flatMap { case (source, _, facts) =>
      facts.map(_.dealias).collect {
        case AppliedType(tycon, List(g, b, parent, field)) if tycon.typeSymbol == TypeRepr.of[Produces].typeSymbol =>
          Produced(source, literal(g), b, literal(parent), literal(field))
      }
    }
    val consumed = sourceTypes.flatMap { case (source, _, facts) =>
      facts.map(_.dealias).collect {
        case AppliedType(tycon, List(p, parent, field)) if tycon.typeSymbol == TypeRepr.of[Consumes].typeSymbol =>
          Consumed(source, p, literal(parent), literal(field))
      }
    }

    // ---- 2. merge the fragments: the function that startup runs today ----

    val schema = Schema.merge(sourceTypes.map { case (id, text, _) => SdlFragment(id, text) }) match {
      case Left(problems) =>
        report.errorAndAbort(
          problems.toChain.toList.map(_.render).mkString("the schema fragments do not merge:\n  ", "\n  ", "")
        )
      case Right(merged)  => merged
    }

    // ---- 3. coverage, on the merged schema ----

    val roots                                                   = List(schema.query, schema.mutation, schema.subscription).flatten.toSet
    // a field that an interface's resolver serves needs no resolver of its own: the interface's is required instead
    val required                                                = schema.types.values.toList.flatMap { tpe =>
      tpe.fields
        .filter(f => (f.fromExtension && f.servedBy.isEmpty) || roots(tpe.name))
        .map(f => (f.origin.source, tpe.name, f.name))
    }.toSet
    def servedBy(parent: String, field: String): Option[String] =
      schema.types.get(parent).flatMap(_.fields.find(_.name == field)).flatMap(_.servedBy)
    val served                                                  = produced.map(p => (p.source, p.parent, p.field))
    // a resolver in a source that does not declare its field is one mistake, so it is one message
    val misplaced                                               = for {
      (owner, parent, field)     <- (required -- served).toList.sorted
      (other, `parent`, `field`) <- (served.toSet -- required).toList.sorted
    } yield (owner, other, parent, field)
    misplaced.foreach { case (owner, other, parent, field) =>
      errors += s"source '$other' resolves $parent.$field, but source '$owner' declares that field; the resolver must be in the source that declares the field"
    }
    val reported                                                = misplaced.flatMap { case (owner, other, parent, field) =>
      List((owner, parent, field), (other, parent, field))
    }.toSet
    (required -- served -- reported).toList.sorted.foreach { case (source, parent, field) =>
      errors += s"source '$source' has no resolver for $parent.$field"
    }
    (served.toSet -- required -- reported).toList.sorted.foreach { case (source, parent, field) =>
      servedBy(parent, field) match {
        case Some(interface) =>
          errors += s"source '$source' resolves $parent.$field, which the resolver of $interface.$field serves; remove this resolver, or declare the field in another source to give $parent its own"
        case None            =>
          errors += s"source '$source' resolves $parent.$field, which its SDL does not require"
      }
    }
    served.groupBy(identity).collect { case (key, many) if many.size > 1 => key }.foreach {
      case (source, parent, field) =>
        errors += s"source '$source' resolves $parent.$field more than one time"
    }

    // ---- 4. shape check: each resolver's Scala result type against its SDL type ----

    val builtin                        = Set("Int", "Float", "String", "Boolean", "ID")
    def isLeaf(named: String): Boolean =
      builtin(named) || schema.types
        .get(named)
        .exists(t => t.kind == TypeKind.ScalarType || t.kind == TypeKind.EnumType)

    def possible(tpe: SdlTypeDef): List[String] = tpe.kind match {
      case TypeKind.ObjectType    => List(tpe.name)
      case TypeKind.UnionType     => tpe.unionMembers
      case TypeKind.InterfaceType =>
        schema.types.values.toList
          .filter(t => t.kind == TypeKind.ObjectType && t.interfaces.contains(tpe.name))
          .map(_.name)
      case _                      => Nil
    }

    // ---- 4a. the cases of each sealed type: each case is the member of its name, where no binding of its own says
    // another member. Each case must be a member, and each member must have a case.

    /** The case classes of a sealed type, and of each sealed type inside it. */
    def sealedCases(tpe: TypeRepr): List[TypeRepr] = tpe.typeSymbol.children.flatMap { child =>
      if (child.flags.is(Flags.Sealed) && !child.flags.is(Flags.Case)) sealedCases(child.typeRef)
      else List(child.typeRef)
    }

    // a case that is not a member has its message here, so not also where a resolver returns it
    val notMembers    = mutable.Set.empty[String]
    val bySealedTrait = sealedTraits.toList.flatMap { case (name, sealedType) =>
      val written = s"ObjectType.sealedTrait[\"$name\", ${sealedType.name}]"
      schema.types.get(name).filter(t => t.kind == TypeKind.UnionType || t.kind == TypeKind.InterfaceType) match {
        case None        =>
          errors += s"$written: the schema has no union or interface $name"
          notMembers ++= sealedCases(sealedType).map(_.typeSymbol.fullName)
          Nil
        case Some(group) =>
          val members  = possible(group)
          val listed   = members.sorted.mkString(", ")
          // each case, with the members that it is: what its own ObjectType says, or else the member of its name
          val resolved = sealedCases(sealedType).map { cls =>
            val own = explicitObjects.toList.collect { case (member, bound) if bound =:= cls => member }
            (cls, if (own.nonEmpty) own else List(cls.typeSymbol.name), own.isEmpty)
          }
          resolved.foreach { case (cls, names, byName) =>
            if (!names.exists(members.contains)) {
              notMembers += cls.typeSymbol.fullName
              errors += s"$written: the case ${cls.name} is not a member of $name ($listed)" +
                (if (byName) s". Give ObjectType[\"<member>\", ${cls.name}] for it" else "")
            }
          }
          val covered  = resolved.flatMap(_._2).toSet
          members.filterNot(covered).sorted.foreach { member =>
            errors += s"$written: the member $member of $name has no case in ${sealedType.name}"
          }
          resolved.collect { case (cls, names, true) if names.exists(members.contains) => names.head -> cls }
      }
    }

    /** Each class that is an SDL object type, from each `ObjectType` and from each sealed type. */
    val declaredObjects: List[(String, TypeRepr)] = explicitObjects.toList ++ bySealedTrait

    def render(ref: SdlRef): String = ref match {
      case SdlRef.Named(n)   => n
      case SdlRef.ListOf(o)  => s"[${render(o)}]"
      case SdlRef.NonNull(o) => s"${render(o)}!"
    }

    /** Each Scala class that reaches the response, with the GraphQL object type that it is. Insertion order. */
    val bound = mutable.LinkedHashMap.empty[(String, String), (TypeRepr, SdlTypeDef)]

    /** The classes that do not fit their SDL type. A resolver that reads such a class as its parent is not checked: the
      * class must change, so a message about the parent would be a second message for one mistake.
      */
    val misfits = mutable.Set.from(notMembers)

    def unOption(tpe: TypeRepr): Option[TypeRepr] = tpe.dealias.asType match {
      case '[Option[a]] => Some(TypeRepr.of[a])
      case _            => None
    }

    def checkValue(scala: TypeRepr, sdl: SdlRef, at: String): Unit = sdl match {
      case SdlRef.NonNull(inner) =>
        unOption(scala) match {
          case Some(_) => errors += s"$at: the SDL type ${render(sdl)} is non-null, but the Scala type is ${scala.name}"
          case None    => checkPresent(scala, inner, at)
        }
      case nullable              => checkPresent(unOption(scala).getOrElse(scala), nullable, at)
    }

    def checkPresent(scala: TypeRepr, sdl: SdlRef, at: String): Unit = sdl match {
      case SdlRef.NonNull(inner)  => checkPresent(scala, inner, at)
      case SdlRef.ListOf(element) =>
        scala.dealias.baseType(TypeRepr.of[Iterable[Any]].typeSymbol) match {
          case AppliedType(_, List(item)) => checkValue(item, element, at)
          case _                          => errors += s"$at: the SDL type ${render(sdl)} is a list, but the Scala type is ${scala.name}"
        }
      case SdlRef.Named(named)    =>
        if (isLeaf(named)) checkLeaf(scala, named, at)
        else
          schema.types.get(named) match {
            case Some(tpe) => checkComposite(scala, tpe, at)
            case None      => errors += s"$at: the SDL type '$named' is not defined"
          }
    }

    /** The Scala types that a built-in scalar is, with how each is written. No `Encoder` is looked for. */
    lazy val primitives: Map[String, List[(TypeRepr, Expr[Any => Json])]] = {
      val string  = TypeRepr.of[String]  -> '{ (value: Any) => Json.fromString(value.asInstanceOf[String]) }
      val int     = TypeRepr.of[Int]     -> '{ (value: Any) => Json.fromInt(value.asInstanceOf[Int]) }
      val short   = TypeRepr.of[Short]   -> '{ (value: Any) => Json.fromInt(value.asInstanceOf[Short].toInt) }
      val byte    = TypeRepr.of[Byte]    -> '{ (value: Any) => Json.fromInt(value.asInstanceOf[Byte].toInt) }
      val double  = TypeRepr.of[Double]  -> '{ (value: Any) => Json.fromDoubleOrNull(value.asInstanceOf[Double]) }
      val float   = TypeRepr.of[Float]   -> '{ (value: Any) => Json.fromFloatOrNull(value.asInstanceOf[Float]) }
      val boolean = TypeRepr.of[Boolean] -> '{ (value: Any) => Json.fromBoolean(value.asInstanceOf[Boolean]) }
      Map(
        "String"  -> List(string),
        "ID"      -> List(string),
        "Int"     -> List(int, short, byte),
        "Float"   -> List(double, float),
        "Boolean" -> List(boolean)
      )
    }

    /** How one value of a leaf type is written, or why its Scala type is not accepted. The rule is closed:
      *
      *   - a type with a binding is the bound Scala type, and the binding writes it;
      *   - a built-in scalar is its own Scala type, or a type that a `ServerBinding.result` gives it;
      *   - an enum with no binding is one of its values, as a string literal.
      */
    def leafOf(scala: TypeRepr, named: String, at: String): Either[String, Expr[Any => Json]] =
      boundTypes.get(named) match {
        case Some(expected)                                                      =>
          if (scala <:< expected) Right('{ ComposeMacro.writer($bindings, ${ Expr(named) }) })
          else Left(s"$at: the SDL type $named is bound to ${expected.name}, but the Scala type is ${scala.name}")
        case None if builtin(named)                                              =>
          val own    = primitives(named)
          val result = resultTypes.collectFirst { case (key, (`named`, bound)) if scala <:< bound => key }
          (own.collectFirst { case (primitive, write) if scala <:< primitive => write }, result) match {
            case (Some(write), _)  => Right(write)
            case (None, Some(key)) => Right('{ ComposeMacro.writer($bindings, ${ Expr(key) }) })
            case (None, None)      =>
              Left(
                s"$at: the SDL type $named is the Scala type ${own.head._1.name}, but the Scala type is ${scala.name}. " +
                  s"Return ${own.head._1.name}, or give ServerBinding.result[\"$named\", ${scala.name}] with the bindings " +
                  "of the fragment"
              )
          }
        case None if schema.types.get(named).exists(_.kind == TypeKind.EnumType) =>
          val values = schema.types(named).enumValues.map(_.name)
          val union  = values.map(value => ConstantType(StringConstant(value)): TypeRepr).reduceOption(OrType(_, _))
          if (union.exists(scala <:< _)) Right('{ (value: Any) => Json.fromString(value.asInstanceOf[String]) })
          else
            Left(
              s"$at: the SDL enum $named is one of its values as a string literal (${values.map(v => s"\"$v\"").mkString(" | ")}), " +
                s"but the Scala type is ${scala.name}. Use the type that the fragment gives the enum, or give " +
                s"Binding.enumeration[\"$named\", …] for a Scala enum"
            )
        case None                                                                =>
          Left(s"$at: the SDL type $named has no binding in a fragment of these sources")
      }

    def checkLeaf(scala: TypeRepr, named: String, at: String): Unit =
      leafOf(scala, named, at).left.foreach(errors += _)

    /** The member of a class that holds a field of its SDL type: a case field, or else a public member with no
      * parameters, such as a `val`, a `def`, or a forwarder that `export` makes. So a class can hold the fields that
      * its SDL type inherits in one value that it exports.
      */
    def fieldMember(cls: TypeRepr, name: String): Option[Symbol] = {
      // the members of these classes are not fields of an SDL type, whatever their names
      val notFields = Set("scala.Any", "java.lang.Object", "scala.Product", "scala.Equals")
      val symbol    = cls.typeSymbol
      symbol.caseFields.find(_.name == name).orElse {
        (symbol.fieldMember(name) :: symbol.methodMember(name)).find { member =>
          member.exists && member.paramSymss.isEmpty && !notFields(member.owner.fullName) &&
          !member.flags.is(Flags.Private) && !member.flags.is(Flags.Protected) && member.privateWithin.isEmpty
        }
      }
    }

    /** The type of a field's member: what a parameterless `def` returns, widened from the singleton type that a
      * forwarder of `export` has, such as `common.id.type`, to the type of the value.
      */
    def fieldType(cls: TypeRepr, member: Symbol): TypeRepr = cls.memberType(member).widenByName.widen

    def checkComposite(scala: TypeRepr, sdl: SdlTypeDef, at: String): Unit = {
      val symbol = scala.dealias.typeSymbol
      if (sdl.kind == TypeKind.ObjectType) {
        // An ObjectType is optional here: the field says which SDL type the class is. A class with an ObjectType must
        // be that SDL type.
        val names = boundNames(scala)
        if (names.nonEmpty && !names.contains(sdl.name)) {
          if (misfits.add(symbol.fullName))
            errors += s"$at: ${scala.name} is the object type ${names.mkString(" and ")}, but the SDL type here is ${sdl.name}"
        } else if (!symbol.flags.is(Flags.Case)) {
          misfits += symbol.fullName
          errors += s"$at: ${scala.name} is not a case class, so its fields cannot be matched to the SDL type ${sdl.name}"
        } else
          // The key is the SDL type and the class. One class can be several SDL types: `Connection[Pet]` is a
          // `PetConnection` and `Connection[Owner]` is an `OwnerConnection`, and each gets its own accessors.
          bound.get((sdl.name, symbol.fullName)) match {
            case Some((other, _)) if !(other =:= scala.dealias) =>
              errors += s"$at: the SDL type ${sdl.name} is ${other.name} in one place and ${scala.name} in another; one class can be one SDL type with one set of type arguments only"
            case Some(_)                                        => ()
            case None                                           =>
              bound((sdl.name, symbol.fullName)) = (scala.dealias, sdl)
              val before = errors.size
              sdl.fields.filterNot(_.fromExtension).foreach { field =>
                fieldMember(scala, field.name) match {
                  case None         =>
                    errors += s"$at: the SDL type ${sdl.name} declares `${field.name}: ${render(field.tpe)}`, but ${scala.name} has no field `${field.name}`"
                  case Some(member) => checkValue(fieldType(scala, member), field.tpe, s"$at.${field.name}")
                }
              }
              if (errors.size > before) misfits += symbol.fullName
          }
      } else
        // A union or an interface: the ObjectType of each class says which member it is
        cases(scala).foreach { cls =>
          val members = possible(sdl)
          val listed  = members.sorted.mkString(", ")
          val names   = boundNames(cls)
          names.filter(members.contains) match {
            case List(member)         => checkComposite(cls, schema.types(member), at)
            case Nil if names.isEmpty =>
              if (misfits.add(cls.typeSymbol.fullName))
                errors += s"$at: ${cls.name} has no ObjectType as a member of the SDL type ${sdl.name} ($listed). " +
                  s"In the file that defines ${cls.typeSymbol.name}, write `ObjectType[\"<member>\", ${cls.name}]`, " +
                  "and give it to the composition after the sources"
            // one message for each class, not one for each place that returns it
            case Nil                  =>
              if (misfits.add(cls.typeSymbol.fullName))
                errors += s"$at: ${cls.name} is the object type ${names.mkString(" and ")}, which is not a member of the SDL type ${sdl.name} ($listed)"
            case several              =>
              if (misfits.add(cls.typeSymbol.fullName))
                errors += s"$at: ${cls.name} is the object types ${several.sorted.mkString(" and ")}, which are all members of the SDL type ${sdl.name}, so a value of ${cls.name} cannot tell which it is"
          }
        }
    }

    /** The SDL object types that an `ObjectType` says a class is. */
    def boundNames(cls: TypeRepr): List[String] =
      declaredObjects.collect { case (name, bound) if bound =:= cls.dealias => name }.distinct.sorted

    /** The classes that a Scala type can be: the parts of `A | B`, and the cases of a sealed type. */
    def cases(tpe: TypeRepr): List[TypeRepr]    = tpe.dealias match {
      case OrType(left, right) => cases(left) ++ cases(right)
      case other               =>
        val symbol = other.typeSymbol
        if (symbol.flags.is(Flags.Sealed) && !symbol.flags.is(Flags.Case))
          symbol.children.flatMap(c => cases(c.typeRef))
        else List(other)
    }

    // a leaf that a resolver returns directly (a root scalar, or a scalar that a source adds to a type)
    val leaves = List.newBuilder[Expr[(FieldCoordinate, Any => Json)]]

    /** The Scala type of one value of a leaf: what is inside `Option` and each list. */
    def leafElement(scala: TypeRepr, sdl: SdlRef): TypeRepr =
      (unOption(scala), sdl) match {
        case (Some(inner), _)               => leafElement(inner, sdl)
        case (None, SdlRef.NonNull(inner))  => leafElement(scala, inner)
        case (None, SdlRef.ListOf(element)) =>
          scala.dealias.baseType(TypeRepr.of[Iterable[Any]].typeSymbol) match {
            case AppliedType(_, List(item)) => leafElement(item, element)
            // not a list: `checkValue` has an error for this
            case _                          => scala
          }
        case (None, SdlRef.Named(_))        => scala
      }

    /** How a leaf is written: by its binding, or as the Scala type of its built-in scalar. No `Encoder` is looked for
      * here, so no given where the sources are composed can change what is written.
      */
    def leafWriter(scala: TypeRepr, sdl: SdlRef, at: String): Option[Expr[Any => Json]] =
      // a type that is not accepted has its message from the shape check, so there is none here
      leafOf(leafElement(scala, sdl), sdl.named, at).toOption.map(boundWriter(scala, sdl, _))

    /** The binding writes one value. This adds what is around it: `Option` and each list. */
    def boundWriter(scala: TypeRepr, sdl: SdlRef, one: Expr[Any => Json]): Expr[Any => Json] =
      (unOption(scala), sdl) match {
        case (Some(inner), _)               =>
          val present = boundWriter(inner, sdl, one)
          '{ (value: Any) => value.asInstanceOf[Option[Any]].fold(Json.Null)($present) }
        case (None, SdlRef.NonNull(inner))  => boundWriter(scala, inner, one)
        case (None, SdlRef.ListOf(element)) =>
          scala.dealias.baseType(TypeRepr.of[Iterable[Any]].typeSymbol) match {
            case AppliedType(_, List(item)) =>
              val each = boundWriter(item, element, one)
              '{ (value: Any) => Json.fromValues(value.asInstanceOf[Iterable[Any]].map($each)) }
            // not a list: `checkValue` has an error for this
            case _                          => one
          }
        case (None, SdlRef.Named(_))        => one
      }

    produced.foreach { p =>
      schema.types.get(p.parent).flatMap(_.fields.find(_.name == p.field)).foreach { field =>
        checkValue(p.scala, field.tpe, p.at)
        if (isLeaf(field.tpe.named))
          leafWriter(p.scala, field.tpe, p.at).foreach { write =>
            leaves += '{ FieldCoordinate(${ Expr(p.parent) }, ${ Expr(p.field) }) -> $write }
          }
      }
    }

    // ---- 5. links: every Scala class that is a keyed resolver's parent type must be what its key function takes ----

    consumed.foreach { c =>
      val parents = schema.types.get(c.parent).toList.flatMap(possible).toSet
      val classes = bound.values.filter { case (_, sdl) => parents(sdl.name) }.toList
      classes.foreach { case (scala, sdl) =>
        if (!misfits(scala.typeSymbol.fullName) && !(scala <:< c.scala))
          errors += s"${c.at} reads its parent as ${c.scala.name}, but ${sdl.name} values are ${scala.name}"
      }
    }

    // ---- 6. durable: a codec for every resolver result type ----

    val codecs = List.newBuilder[Expr[((String, FieldCoordinate), SnapshotCodec)]]
    if (isDurable)
      produced.foreach { p =>
        // a keyed resolver's result type is the type of each value, which is what a node result holds
        p.scala.asType match {
          case '[t] =>
            (Expr.summon[Encoder[t]], Expr.summon[Decoder[t]]) match {
              case (Some(enc), Some(dec)) =>
                codecs += '{
                  (${ Expr(p.source) }, FieldCoordinate(${ Expr(p.parent) }, ${ Expr(p.field) })) -> SnapshotCodec(
                    (value: Any) => $enc(value.asInstanceOf[t]),
                    (json: Json) => $dec.decodeJson(json).left.map(_.getMessage)
                  )
                }
              case _                      =>
                errors += s"${p.at}: a durable server needs an io.circe.Encoder and Decoder for its result type ${p.scala.name}"
            }
        }
      }

    // ---- 7. generate one accessor for each field of each bound class ----

    val objects = bound.values.toList.map { case (scala, sdl) =>
      scala.asType match {
        case '[c] =>
          val fields       = sdl.fields.filterNot(_.fromExtension).flatMap { field =>
            fieldMember(scala, field.name).map { member =>
              val memberType                   = fieldType(scala, member)
              def read(value: Expr[Any]): Term = Select('{ $value.asInstanceOf[c] }.asTerm, member)
              val access: Expr[FieldAccess]    =
                if (isLeaf(field.tpe.named))
                  leafWriter(memberType, field.tpe, s"${sdl.name}.${field.name} on ${scala.name}") match {
                    case Some(write) => '{ FieldAccess.Leaf((value: Any) => $write(${ read('value).asExpr })) }
                    case None        => '{ FieldAccess.Leaf(_ => Json.Null) }
                  }
                else '{ FieldAccess.Composite((value: Any) => ${ read('value).asExpr }) }
              '{ ${ Expr(field.name) } -> $access }
            }
          }
          // type arguments are erased at runtime, so the class is that of the type constructor
          val runtimeClass = Literal(ClassOfConstant(scala.typeSymbol.typeRef)).asExprOf[Class[?]]
          '{ (${ Expr(sdl.name) }, $runtimeClass) -> ObjectAccess(${ Expr(sdl.name) }, Map(${ Varargs(fields) }*)) }
      }
    }

    if (sys.env.contains("TORPOR_PROTO_TIMING"))
      report.info(
        s"compose macro: ${(System.nanoTime() - started) / 1000000} ms, ${sourceTypes.size} sources, ${produced.size} resolvers, ${bound.size} classes"
      )

    if (errors.nonEmpty)
      report.errorAndAbort(errors.toList.distinct.mkString("the sources do not compose:\n  ", "\n  ", ""))

    (
      '{ Map(${ Varargs(objects) }*) },
      '{ Map(${ Varargs(leaves.result()) }*) },
      '{ Map(${ Varargs(codecs.result()) }*) }
    )
  }
}
