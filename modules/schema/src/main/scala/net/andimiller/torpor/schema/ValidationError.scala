package net.andimiller.torpor.schema

/** Why a query document is refused before it is planned.
  *
  * `rule` names the check. For a rule of the specification it is the name that the validator gives it, such as
  * `UndefinedField`. Torpor adds a small number of its own, which are in [[ValidationError]]'s companion.
  */
final case class ValidationError(rule: String, detail: String, origin: Origin) {
  def render: String = s"${origin.render}: $detail"
}

object ValidationError {

  /** The document is not GraphQL. */
  val Syntax = "Syntax"

  /** No operation, or more than one, matches the operation name of the request. */
  val OperationSelection = "OperationSelection"

  /** The schema has no root type for the kind of operation. */
  val OperationType = "OperationType"

  /** The document is valid GraphQL that Torpor does not run. */
  val Unsupported = "Unsupported"
}
