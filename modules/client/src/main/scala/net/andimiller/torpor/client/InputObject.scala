package net.andimiller.torpor.client

import scala.language.dynamics
import scala.quoted.*

/** An input object written with `input(name = value, …)`. Its type lists each field it was given and the type of the
  * value, which is what a typed operation checks against the schema's input type when it is passed as a variable. The
  * values stay Scala values: the operation writes them, as the input type and the bindings say.
  */
final class InputObject[+Fields <: Tuple] private[client] (
    /** Not part of the API: the generated code reads it. */
    val values: Map[String, Any]
) {
  override def toString: String =
    values.toList.map { case (name, value) => s"$name = $value" }.mkString("input(", ", ", ")")
}

object InputObject {

  /** Called by code the macro generates; not part of the API. */
  def of[Fields <: Tuple](fields: List[(String, Any)]): InputObject[Fields] = new InputObject(fields.toMap)
}

/** Writes an input object from named fields:
  * {{{
  * input(species = "DOG", first = Some(10), nickname = null)
  * }}}
  * A field that is `None` is left out, and one that is `null` is sent as null, which is not the same thing when the
  * field has a default. Nothing is checked here. Passing the result to a typed operation checks its fields against the
  * input type the operation's variable declares.
  */
object input extends Dynamic {

  transparent inline def applyDynamicNamed(inline method: String)(inline fields: (String, Any)*): InputObject[?] =
    ${ TypedMacro.input('fields) }
}
