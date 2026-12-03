package net.andimiller.torpor.examples.esiclient

import cats.effect.{ExitCode, IO, IOApp}
import net.andimiller.torpor.client.GraphQLClient
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.implicits.*

/** `sbt "esi/run"` in one terminal, then `sbt "esiClient/run <character name>"` in another. */
object Main extends IOApp {

  def run(args: List[String]): IO[ExitCode] =
    EmberClientBuilder
      .default[IO]
      .build
      .use { http =>
        val directory = new EveDirectory[IO](new GraphQLClient[IO](http, uri"http://localhost:8080/graphql"))

        directory
          .affiliationOf(args.mkString(" "))
          .flatMap(found => IO.println(found.getOrElse("ESI knows no such character")))
          .as(ExitCode.Success)
      }
}
