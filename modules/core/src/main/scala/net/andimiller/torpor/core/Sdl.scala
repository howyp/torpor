package net.andimiller.torpor.core

/** A fragment of SDL, as `schema.definition("""…""")` gives it. Its type carries the SDL text, so the macro that
  * composes sources can merge the fragments.
  *
  * The macro refines the value with one member for each type, each with one member for each field. So
  * `sdl.Query.character` compiles only if the SDL declares `Query.character`, and an editor can complete it.
  *
  * The fragment also holds its bindings, and the shape of the arguments of each field. A source asks it for the reader
  * of each field that it resolves.
  */
final class Sdl[Text <: String] private[torpor] (
    val text: String,
    private[torpor] val arguments: Map[FieldCoordinate, ArgumentShape],
    private[torpor] val bindings: Map[String, TypeBinding[?, ?]]
) extends Selectable {

  /** `sdl.Query`. The refinement of the macro decides which names compile; this only builds the value. */
  def selectDynamic(typeName: String): Sdl.TypeFields = Sdl.TypeFields(typeName)

  /** Reads the arguments of a field of this fragment from the values of the plan. */
  private[torpor] def readArguments(field: FieldCoordinate, written: List[Argument]): Either[String, Any] =
    arguments.get(field) match {
      case Some(shape) => shape.read(Value.ObjectValue(written.map(a => a.name -> a.value)), bindings)
      case None        => Left(s"the fragment does not declare ${field.render}")
    }
}

object Sdl {

  /** The name of the type member that holds the Scala type of a binding: `bound Date`. No source code can write this
    * name. The fragment macro writes these members, and the macro that composes sources reads them.
    */
  private[torpor] val BoundPrefix = "bound "

  /** The same, for a result binding: `result ID as PetId`. */
  private[torpor] val ResultPrefix = "result "

  /** The value that a binding came from: `origin Date` is the name of that value as a literal type, or its singleton
    * type. Two fragments have the same binding for an SDL type when this type is the same, which the compiler can see.
    */
  private[torpor] val OriginPrefix = "origin "

  final class TypeFields(typeName: String) extends Selectable {
    def selectDynamic(fieldName: String): FieldCoordinate = FieldCoordinate(typeName, fieldName)
  }
}
