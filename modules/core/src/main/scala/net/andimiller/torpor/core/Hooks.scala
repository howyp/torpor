package net.andimiller.torpor.core

import cats.Applicative
import cats.effect.Resource
import cats.syntax.all.*

import scala.concurrent.duration.FiniteDuration

/** What the error mapper gives for a resolver's failure: the message and the code that the client reads. The executor
  * adds the path.
  */
final case class HookError(message: String, code: String)

/** What an application can observe: a span and a timing for each plan node, and a timing for each query. Each has a
  * default that does nothing, so an application picks its logging and tracing backend without a dependency in the core.
  *
  * Hooks only observe. They cannot change a result, so two sets of hooks always compose. The mapping of a resolver's
  * failure to a client's error is not a hook, because only one mapper can decide.
  *
  * Hooks are code, not data: a durable run that resumes uses the hooks of the server that resumes it.
  */
abstract class Hooks[F[_]](using protected val F: Applicative[F]) { self =>

  /** A span around one plan node, which is one batch call. */
  def nodeSpan(coordinate: FieldCoordinate, level: Int): Resource[F, Unit] = Resource.unit[F]

  /** After a node ran. */
  def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration): F[Unit] = F.unit

  /** After a request was planned and run. */
  def onQuery(query: String, elapsed: FiniteDuration): F[Unit] = F.unit

  def compose(other: Hooks[F]): Hooks[F] = new Hooks[F] {
    override def nodeSpan(coordinate: FieldCoordinate, level: Int): Resource[F, Unit]              =
      self.nodeSpan(coordinate, level) >> other.nodeSpan(coordinate, level)
    override def onNode(coordinate: FieldCoordinate, level: Int, elapsed: FiniteDuration): F[Unit] =
      self.onNode(coordinate, level, elapsed) *> other.onNode(coordinate, level, elapsed)
    override def onQuery(query: String, elapsed: FiniteDuration): F[Unit]                          =
      self.onQuery(query, elapsed) *> other.onQuery(query, elapsed)
  }
}

object Hooks {
  def noop[F[_]](using Applicative[F]): Hooks[F] = new Hooks[F] {}
}
