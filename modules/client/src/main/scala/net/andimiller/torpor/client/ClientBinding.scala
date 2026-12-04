package net.andimiller.torpor.client

import io.circe.Decoder

/** A binding that only a client has. A client also takes each [[net.andimiller.torpor.core.Binding]] that it shares
  * with its server: see [[Api.binds]].
  */
sealed abstract class ClientBinding[Name <: String, A] private[client] (
    val name: String,
    private[client] val decoder: Decoder[A]
)

object ClientBinding {

  final class Field[Name <: String, A] private[client] (name: String, decoder: Decoder[A])
      extends ClientBinding[Name, A](name, decoder)

  /** One field of a response, read as `A` by the circe `Decoder` of `A`: `ClientBinding.field["Pet.id", PetId]`. The
    * name is the type and the field, and the field must be a scalar or an enum. A field binding wins over a `Binding`
    * of the type of the field.
    */
  def field[Name <: String, A](using name: ValueOf[Name], decoder: Decoder[A]): Field[Name, A] =
    new Field(name.value, decoder)
}
