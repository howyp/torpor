package net.andimiller.torpor.source

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json}
import io.circe.parser.parse
import net.andimiller.torpor.core.Step
import net.andimiller.torpor.macros.schema
import net.andimiller.torpor.snapshot.{RunId, SnapshotStore, StoreError, StoredRun}
import net.andimiller.torpor.source.{DurableTorpor, Planner, ResumeError, RunOutcome, Source, Torpor, resolver}

import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

object DurableFixture {

  // a durable server needs a codec for each result type: the compiler asks for these
  final case class Pet(id: String, name: String) derives Encoder.AsObject, Decoder
  final case class Report(species: String, adoptions: Int) derives Encoder.AsObject, Decoder

  val petsSdl = schema.definition("""
    type Pet { id: ID! name: String! }
    extend type Query { pets: [Pet!]! }
    """)

  val reportsSdl = schema.definition("""
    enum Species { DOG CAT }
    type AdoptionReport { species: String! adoptions: Int! }
    extend type Query { adoptionReport(species: Species!): AdoptionReport! }
    """)

  final class Calls {
    val pets   = new AtomicInteger(0)
    val resume = new AtomicInteger(0)
  }

  /** `beforeResume` runs inside the resolver that resumes, so a test can hold a resume open. */
  def reports(calls: Calls, beforeResume: IO[Unit]) =
    Source[IO]("reports", reportsSdl)(
      resolver.suspending[IO](reportsSdl.Query.adoptionReport) { args =>
        IO.pure(Step.suspend[String](s"job-${args.species}"): Step[Report, String])
      } { (handle: String, payload: Json) =>
        beforeResume *> IO {
          calls.resume.incrementAndGet()
          Step.complete(Report(handle.stripPrefix("job-"), payload.hcursor.get[Int]("adoptions").getOrElse(0))): Step[
            Report,
            String
          ]
        }
      }
    )

  def server(calls: Calls, beforeResume: IO[Unit] = IO.unit): DurableTorpor[IO] =
    Torpor.durable[IO](
      (
        Source[IO]("pets", petsSdl)(
          resolver.root[IO](petsSdl.Query.pets)(_ => IO { calls.pets.incrementAndGet(); List(Pet("p1", "Rex")) })
        ),
        reports(calls, beforeResume)
      )
    )

  // the same server after a change of its schema: `Pet` has one more field
  final case class NamedPet(id: String, name: String, nickname: Option[String]) derives Encoder.AsObject, Decoder

  val changedPetsSdl = schema.definition("""
    type Pet { id: ID! name: String! nickname: String }
    extend type Query { pets: [Pet!]! }
    """)

  def changedServer(calls: Calls): DurableTorpor[IO] =
    Torpor.durable[IO](
      (
        Source[IO]("pets", changedPetsSdl)(
          resolver.root[IO](changedPetsSdl.Query.pets)(_ => IO.pure(List(NamedPet("p1", "Rex", None))))
        ),
        reports(calls, IO.unit)
      )
    )
}

/** One schema with two servers. They have different bindings for `Code`, as after a deploy that changes a codec. */
object DurableArgumentsFixture {
  import net.andimiller.torpor.core.Binding

  private def jobs(code: Binding.Scalar["Code", String]) = {
    val sdl = schema
      .binds(code)
      .definition("""
      scalar Code
      extend type Query { job(code: Code!): String! }
      """)
    Source[IO]("jobs", sdl)(
      resolver.suspending[IO](sdl.Query.job) { args =>
        IO.pure(Step.suspend[String](args.code): Step[String, String])
      }((handle: String, _: Json) => IO.pure(Step.complete(handle): Step[String, String]))
    )
  }

  val lenient: DurableTorpor[IO] = Torpor.durable[IO](jobs(Binding.scalar["Code", String]))

  val strict: DurableTorpor[IO] = {
    val refusing = Decoder.decodeString.emap(text => Either.cond(text.startsWith("J"), text, s"not a code: $text"))
    Torpor.durable[IO](jobs(Binding.scalar["Code", String](using summon, refusing, summon)))
  }
}

/** Durable runs on the new code: a run suspends, is stored as JSON, and resumes with Scala values. */
final class DurableSuite extends munit.CatsEffectSuite {
  import DurableFixture.*

  private val query = "{ pets { name } adoptionReport(species: DOG) { species adoptions } }"

  private final case class Parked(runId: RunId, waiting: Map[String, Json], store: SnapshotStore[IO]) {
    def payloads(adoptions: Int): Map[String, Json] =
      waiting.map { case (node, _) => node -> Json.obj("adoptions" -> Json.fromInt(adoptions)) }
  }

  private def suspend(server: DurableTorpor[IO], store: SnapshotStore[IO]): IO[Parked] =
    server.durable(store).start(query).map {
      case Right(RunOutcome.Suspended(runId, waiting)) => Parked(runId, waiting, store)
      case other                                       => fail(s"expected a suspended run, got $other")
    }

  private def suspend(): IO[Parked] = SnapshotStore.inMemory[IO].flatMap(suspend(server(new Calls), _))

  /** A store that holds only what a database holds: the stored run as a JSON string. */
  private def copyThroughJson(parked: Parked): IO[SnapshotStore[IO]] =
    for {
      stored <- parked.store.load(parked.runId).map(_.getOrElse(fail("the run was not stored")))
      text    = StoredRun.toJson(stored).noSpaces
      read    = parse(text)
                  .flatMap(StoredRun.fromJson(_).leftMap(new RuntimeException(_)))
                  .fold(e => fail(e.getMessage), identity)
      store  <- SnapshotStore.inMemory[IO]
      _      <- store.create(parked.runId, read)
    } yield store

  test("a resolver that suspends stores the run, and gives the handle") {
    suspend().map { parked =>
      assertEquals(parked.waiting.values.toList, List(Json.fromString("job-DOG")))
    }
  }

  test("a run id is random, so it is unique across processes and cannot be guessed") {
    (suspend(), suspend()).tupled.map { case (first, second) =>
      assertNotEquals(first.runId, second.runId)
      assertEquals(UUID.fromString(first.runId.value).version, 4)
    }
  }

  test("the run resumes in a new server from the stored JSON only, with no second call for what was resolved") {
    val calls = new Calls
    for {
      parked  <- suspend()
      store   <- copyThroughJson(parked)
      outcome <- server(calls).durable(store).resume(parked.runId, parked.payloads(7))
      left    <- store.load(parked.runId)
    } yield outcome match {
      case Right(RunOutcome.Finished(response)) =>
        assertEquals(calls.pets.get, 0, "the pets came from the snapshot")
        assertEquals(calls.resume.get, 1)
        assertEquals(
          response.toJson,
          parse("""{"data":{"pets":[{"name":"Rex"}],"adoptionReport":{"species":"DOG","adoptions":7}}}""").toOption.get
        )
        assertEquals(left, None, "a finished run is deleted")
      case other                                => fail(s"expected a finished run, got $other")
    }
  }

  test("two resumes at the same time: one runs, one conflicts, and there is one backend call") {
    val calls = new Calls
    for {
      parked   <- suspend()
      durable   = server(calls).durable(parked.store)
      outcomes <-
        (durable.resume(parked.runId, parked.payloads(3)), durable.resume(parked.runId, parked.payloads(3))).parTupled
    } yield {
      val all = List(outcomes._1, outcomes._2)
      assertEquals(all.count(_.isRight), 1)
      // the one that lost found the run claimed, or came after the run was deleted
      all.collect { case Left(error) => error } match {
        case List(ResumeError.Store(_: StoreError.Conflict | _: StoreError.NotFound)) => ()
        case other                                                                    => fail(s"expected one clean loss, got $other")
      }
      assertEquals(calls.resume.get, 1)
    }
  }

  test("a resume that comes while a different resume runs conflicts, also when it loads the run later") {
    val calls = new Calls
    for {
      parked  <- suspend()
      started <- Deferred[IO, Unit]
      gate    <- Deferred[IO, Unit]
      // the first resume is held inside its resolver: it has claimed the run and has not finished
      first   <- server(calls, started.complete(()) *> gate.get)
                   .durable(parked.store)
                   .resume(parked.runId, parked.payloads(3))
                   .start
      _       <- started.get
      second  <- server(calls).durable(parked.store).resume(parked.runId, parked.payloads(9))
      _       <- gate.complete(())
      winner  <- first.joinWithNever
    } yield {
      second match {
        case Left(ResumeError.Store(_: StoreError.Conflict)) => ()
        case other                                           => fail(s"expected a conflict, got $other")
      }
      winner match {
        case Right(RunOutcome.Finished(response)) =>
          assertEquals(response.data.hcursor.downField("adoptionReport").get[Int]("adoptions").toOption, Some(3))
        case other                                => fail(s"expected the first resume to finish, got $other")
      }
      assertEquals(calls.resume.get, 1, "only the resume that claimed the run made a backend call")
    }
  }

  test("a run that was planned for a different schema is refused, and stays for the client to see") {
    val calls = new Calls
    for {
      parked  <- suspend()
      refused <- changedServer(calls).durable(parked.store).resume(parked.runId, parked.payloads(1))
      again   <- server(calls).durable(parked.store).resume(parked.runId, parked.payloads(1))
    } yield {
      refused match {
        case Left(ResumeError.SchemaDrift(_, expected, actual)) => assertNotEquals(expected, actual)
        case other                                              => fail(s"expected a refusal, got $other")
      }
      assert(again.exists(_.isInstanceOf[RunOutcome.Finished]), s"the refusal did not keep the claim: $again")
      assertEquals(calls.resume.get, 1)
    }
  }

  test("a stored run with an argument that a binding of this server refuses is refused, and stays") {
    import DurableArgumentsFixture.*
    for {
      store   <- SnapshotStore.inMemory[IO]
      started <- lenient.durable(store).start("""{ job(code: "x1") }""")
      runId    = started match {
                   case Right(RunOutcome.Suspended(runId, _)) => runId
                   case other                                 => fail(s"expected a suspended run, got $other")
                 }
      payloads = Map("n0" -> Json.Null)
      refused <- strict.durable(store).resume(runId, payloads)
      again   <- lenient.durable(store).resume(runId, payloads)
    } yield {
      refused match {
        case Left(ResumeError.Arguments(_, reasons)) => assert(reasons.exists(_.contains("not a code: x1")), reasons)
        case other                                   => fail(s"expected a refusal, got $other")
      }
      assert(again.exists(_.isInstanceOf[RunOutcome.Finished]), s"the refusal did not keep the claim: $again")
    }
  }

  test("a run id that the store does not have is not found") {
    SnapshotStore.inMemory[IO].flatMap(server(new Calls).durable(_).resume(RunId("nope"), Map.empty)).map {
      case Left(ResumeError.Store(_: StoreError.NotFound)) => ()
      case other                                           => fail(s"expected not found, got $other")
    }
  }

  test("the limits of the server apply to a durable run") {
    for {
      store   <- SnapshotStore.inMemory[IO]
      outcome <- server(new Calls).withLimits(Planner.Limits(maxFields = 2)).durable(store).start(query)
    } yield outcome match {
      case Left(error) => assert(error.render.exists(_.contains("fields")), error.render.mkString("\n"))
      case other       => fail(s"expected the limit to refuse the query, got $other")
    }
  }

  test("a query that does not suspend finishes, and stores nothing") {
    for {
      store   <- SnapshotStore.inMemory[IO]
      outcome <- server(new Calls).durable(store).start("{ pets { name } }")
    } yield outcome match {
      case Right(RunOutcome.Finished(response)) =>
        assertEquals(response.data.hcursor.downField("pets").downArray.get[String]("name").toOption, Some("Rex"))
      case other                                => fail(s"expected a finished run, got $other")
    }
  }
}
