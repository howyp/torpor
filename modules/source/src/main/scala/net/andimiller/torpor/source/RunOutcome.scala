package net.andimiller.torpor.source

import io.circe.Json
import net.andimiller.torpor.core.Response
import net.andimiller.torpor.snapshot.{RunId, StoreError}

/** The result of a durable run: done, or parked in the store with the handles a webhook must complete. */
enum RunOutcome {
  case Finished(response: Response)
  case Suspended(runId: RunId, waiting: Map[String, Json])
}

enum ResumeError(val render: String) {
  case Store(error: StoreError) extends ResumeError(error.render)
  case SchemaDrift(runId: RunId, expected: String, actual: String)
      extends ResumeError(
        s"run ${runId.value} was planned against schema $expected but the schema is now $actual; the client must re-issue"
      )
  case Arguments(runId: RunId, refused: List[String])
      extends ResumeError(
        s"run ${runId.value} has arguments that this server cannot read: ${refused.mkString("; ")}; the client must re-issue"
      )
}
