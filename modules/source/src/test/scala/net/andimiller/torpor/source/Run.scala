package net.andimiller.torpor.source

import cats.effect.IO
import net.andimiller.torpor.core.Response
import net.andimiller.torpor.source.Torpor

/** The request path, for a test: a request that is refused fails the test. */
object Run {
  def apply(torpor: Torpor[IO], query: String): IO[Response] =
    torpor.query(query) match {
      case Left(error)     => IO.raiseError(new AssertionError(error.render.mkString("\n")))
      case Right(response) => response
    }
}
