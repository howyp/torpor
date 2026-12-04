package net.andimiller.torpor.client

import io.circe.{Decoder, Json, JsonObject}

import scala.language.dynamics
import scala.quoted.*

/** An operation ready to send: its document, its variables, and how to read its response as `D`. The variables are
  * Scala values until the request is sent: `variables` writes them as JSON.
  */
final class Request[D](
    val document: String,
    val name: Option[String],
    write: () => JsonObject,
    val decoder: Decoder[D]
) {

  /** The variables as JSON, as the request sends them. */
  lazy val variables: JsonObject = write()

  override def toString: String = s"Request(${name.getOrElse("anonymous")})"
}

/** An operation whose types the macro wrote from the schema: `api.operation(document)`, for an [[Api]].
  *
  * `D` is the response: a [[Record]] with a member for each field the document selects. `Variables` lists the variables
  * the document declares, and `Sdl` and `Bound` are the schema and the bindings of the API, which is what lets a call
  * be checked:
  * {{{
  * val pets = petshop.operation("query Pets($first: Int) { pets(first: $first) { name } }")
  *
  * client.run(pets(first = Some(2))).map(_.pets.map(_.name))
  * }}}
  * `pets(first = …)` compiles only if `first` is a variable the document declares and its value fits the variable's
  * type. A variable that must be given a value cannot be left out. One given as `None` is left out, and one given as
  * `null` is sent as null, which a nullable input with a default tells apart.
  *
  * The document that is sent selects `__typename` in each selection set of a union or an interface, as well as what the
  * text selects.
  */
final class TypedOperation[Sdl <: String, Bound <: Tuple, Variables <: Tuple, D](
    val document: String,
    val name: Option[String],
    val decoder: Decoder[D],
    /** Not part of the API: the generated code reads it. The writer of each shared binding, by its name. */
    val writers: Map[String, Any => Json]
) extends Dynamic {

  /** The type of the response, for a signature that needs to name it. */
  type Data = D

  inline def applyDynamicNamed(inline method: String)(inline variables: (String, Any)*): Request[D] =
    ${ TypedMacro.request[Sdl, Bound, Variables, D]('this, 'variables) }

  /** `operation()`, for an operation that needs no variables. */
  inline def applyDynamic(inline method: String)(inline variables: Any*): Request[D] =
    ${ TypedMacro.requestWithout[Sdl, Bound, Variables, D]('this, 'variables) }

  override def toString: String = s"TypedOperation(${name.getOrElse("anonymous")})"
}

object TypedOperation {

  /** Called by code that the macros generate; not part of the API. The elements of a collection given for a list. */
  def elements(value: Any): Iterable[Any] = value match {
    case all: Iterable[?]                 => all
    case all: cats.data.NonEmptyList[?]   => all.toList
    case all: cats.data.NonEmptyVector[?] => all.toVector
    case all: cats.data.NonEmptySeq[?]    => all.toSeq
    case all: cats.data.Chain[?]          => all.toList
    case other                            => throw new IllegalArgumentException(s"not a collection: $other")
  }
}
