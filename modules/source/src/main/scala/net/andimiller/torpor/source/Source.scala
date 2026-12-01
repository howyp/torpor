package net.andimiller.torpor.source

import cats.Functor
import cats.data.NonEmptyList
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json}
import net.andimiller.torpor.core.{Argument, FieldCoordinate, InvalidInputException, Step, Resolver, Sdl, Value}

/** What the type of a resolver records, for the macro that composes sources. */
sealed trait Fact

/** The resolver for `Parent.Field` returns the SDL type `G` as the Scala type `B`. */
sealed abstract class Produces[G <: String, B, Parent <: String, Field <: String] extends Fact

/** The resolver for `Parent.Field` reads its parent, a value of the SDL type `Parent`, as the Scala type `P`. */
sealed abstract class Consumes[P, Parent <: String, Field <: String] extends Fact

/** One resolver. No `Encoder` and no `Decoder` for the result or the parent. `make` takes the function that reads the
  * arguments of the field, which the fragment of the source has.
  */
final class FieldResolver[F[_], Facts <: Tuple](
    val field: FieldCoordinate,
    val make: (List[Argument] => Any) => Resolver[F]
)

/** A fragment and the resolvers for the fields that it must resolve. `S` is the type of the fragment, which has its SDL
  * and its bindings: the macro that composes sources reads both from it.
  */
final class Source[F[_], Id <: String, S <: Sdl[?], Facts <: Tuple](
    val id: String,
    private[torpor] val fragment: S,
    val entries: List[(FieldCoordinate, Resolver[F])]
) {
  val sdl: String = fragment.text

  def apply[Rs <: Matchable](resolvers: Rs)(using Facts =:= EmptyTuple): Source[F, Id, S, Source.FactsOf[Rs]] =
    new Source(id, fragment, Source.entries[F](fragment, resolvers))
}

object Source {
  type FactsOf[Rs] <: Tuple = Rs match {
    case FieldResolver[?, facts] => facts
    case EmptyTuple              => EmptyTuple
    case r *: rest               => Tuple.Concat[FactsOf[r], FactsOf[rest]]
  }

  def apply[F[_]]: Start[F] = new Start[F]

  final class Start[F[_]] {
    def apply[Id <: String & Singleton, S <: Sdl[?]](id: Id, sdl: S): Source[F, Id, S, EmptyTuple] =
      new Source(id, sdl, Nil)
  }

  /** The fragment reads the arguments of each field that the source resolves. A value that a binding refuses is bad
    * input for that field.
    */
  private def entries[F[_]](fragment: Sdl[?], resolvers: Matchable): List[(FieldCoordinate, Resolver[F])] =
    resolvers match {
      case resolver: FieldResolver[F, ?] @unchecked =>
        val read = (written: List[Argument]) =>
          fragment.readArguments(resolver.field, written) match {
            case Right(arguments) => arguments
            case Left(why)        =>
              throw new InvalidInputException(s"cannot read the arguments of ${resolver.field.render}: $why")
          }
        List(resolver.field -> resolver.make(read))
      case tuple: Tuple                             =>
        tuple.productIterator.toList.flatMap(e => entries[F](fragment, e.asInstanceOf[Matchable]))
      case other                                    => throw new IllegalArgumentException(s"not a resolver: $other")
    }

  def all[F[_]](sources: Matchable): List[Source[F, ?, ?, ?]] = sources match {
    case source: Source[F, ?, ?, ?] @unchecked => List(source)
    case tuple: Tuple                          => tuple.productIterator.toList.flatMap(e => all[F](e.asInstanceOf[Matchable]))
    case other                                 => throw new IllegalArgumentException(s"not a source: $other")
  }
}

object resolver {

  def root[F[_]]: RootStart[F] = new RootStart[F]

  final class RootStart[F[_]] {
    def apply[T <: String, N <: String, A, R <: String](c: FieldCoordinate.Of[T, N, A, R]): Root[F, T, N, A, R] =
      new Root(c)
  }

  final class Root[F[_], T <: String, N <: String, A, R <: String](c: FieldCoordinate) {
    def apply[B](run: A => F[B])(using Functor[F]): FieldResolver[F, Produces[R, B, T, N] *: EmptyTuple] =
      new FieldResolver(c, read => Resolver.Root(arguments => run(read(arguments).asInstanceOf[A]).map(b => b: Any)))
  }

  def field[F[_]]: FieldStart[F] = new FieldStart[F]

  final class FieldStart[F[_]] {
    def apply[T <: String, N <: String, A, R <: String](c: FieldCoordinate.Of[T, N, A, R]): Field[F, T, N, A, R] =
      new Field(c)
  }

  final class Field[F[_], T <: String, N <: String, A, R <: String](c: FieldCoordinate) {
    def key[P, K](extract: P => K): Keyed[F, T, N, A, R, P, K]                 = new Keyed(c, (p: P) => Some(extract(p)))
    def optionalKey[P, K](extract: P => Option[K]): Keyed[F, T, N, A, R, P, K] = new Keyed(c, extract)
  }

  final class Keyed[F[_], T <: String, N <: String, A, R <: String, P, K](c: FieldCoordinate, extract: P => Option[K]) {
    def batch[V](run: (A, NonEmptyList[K]) => F[Map[K, V]])(using
        Functor[F]
    ): FieldResolver[F, (Consumes[P, T, N], Produces[R, V, T, N])] =
      new FieldResolver(
        c,
        read =>
          Resolver.Batch(
            key = parent => extract(parent.asInstanceOf[P]),
            batch = (arguments, keys) =>
              run(read(arguments).asInstanceOf[A], keys.asInstanceOf[NonEmptyList[K]])
                .map(_.asInstanceOf[Map[Any, Any]])
          )
      )
  }

  def suspending[F[_]]: SuspendingStart[F] = new SuspendingStart[F]

  final class SuspendingStart[F[_]] {
    def apply[T <: String, N <: String, A, R <: String](c: FieldCoordinate.Of[T, N, A, R]): Suspending[F, T, N, A, R] =
      new Suspending(c)
  }

  final class Suspending[F[_], T <: String, N <: String, A, R <: String](c: FieldCoordinate) {
    def apply[H, B](start: A => F[Step[B, H]])(resume: (H, Json) => F[Step[B, H]])(using
        functor: Functor[F],
        encoder: Encoder[H],
        decoder: Decoder[H]
    ): FieldResolver[F, Produces[R, B, T, N] *: EmptyTuple] = {
      def erased(step: F[Step[B, H]]): F[Step[Any, Json]] = step.map {
        case Step.Complete(value) => Step.Complete(value)
        case Step.Suspend(handle) => Step.Suspend(encoder(handle))
      }
      new FieldResolver(
        c,
        read =>
          Resolver.Suspending(
            start = arguments => erased(start(read(arguments).asInstanceOf[A])),
            resume = (handle, payload) =>
              decoder.decodeJson(handle) match {
                case Left(error)    => throw new InvalidInputException(s"cannot decode handle for ${c.render}: $error")
                case Right(decoded) => erased(resume(decoded, payload))
              }
          )
      )
    }
  }
}
