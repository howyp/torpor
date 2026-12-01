# Roadmap and the suspension contract

The README tells what works. This file tells what comes next, and what a durable run guarantees.

## What comes next

| Item | Scope | Done when |
| --- | --- | --- |
| Mutations in series | The specification says that the root fields of a mutation run one after the other. They run at the same time now. The plan must record the kind of the operation. | The root fields of a mutation run in the order of the query, and a test shows it |
| Durable identity | The caller and its claims in each snapshot. Resume tokens with a time limit, bound to the caller. | A resume with the token of a different caller is refused |
| Postgres store tests | Integration tests for the skunk store | The store contract passes against a real database |
| Incremental delivery | `@defer` over SSE. A client connects again with a token, on the same wire format. | A client that connects again gets only the payloads that it did not get |
| Typed client | The client reads the golden file and checks each operation when it compiles | An operation that the schema does not permit does not compile |
| Costs | A cost for each node, metrics, and a timeout and retries for each node | `Explain` shows the nodes that can suspend, and the cost of each level |

Done: the composition of sources at compile time, values that stay Scala values between resolvers, validation and introspection by Sangria, durable runs with one writer for each run, `Explain`, and the golden file.

## What Torpor leaves to Sangria

Torpor does not implement a second time what the GraphQL specification defines. Sangria has the parser, the type system, the validation rules, input coercion, introspection and SDL rendering. Torpor has composition, ownership of types and fields, plans, batched execution and durable runs.

Sangria is not in the public API. A test reads each public signature of the library modules and fails if one has a Sangria type.

## Suspension contract

These are commitments.

- **A node always gives a result.** A resolver that fails gives an error value. Nothing raises into the scheduler, because a raised error cancels the fibers that run and loses a handle that waits. Torpor also catches an exception that a resolver throws.
- **A node suspends as a whole.** `Pet.owner` cannot suspend for one pet of ten. The group completes, suspends or fails together. Only root fields can suspend.
- **One writer for each run.** A resume takes the run in the store with `SnapshotStore.claim` before it does work. The second webhook gets `Conflict` and does nothing. A resume that fails, or that finds a different schema, releases its claim.
- **A different schema is refused.** Each snapshot has a fingerprint of the merged schema. `resume` refuses a snapshot with a different fingerprint, with a typed error. So a deploy that changes the schema stops the runs that are suspended. There is no migration of snapshots.
- **No cancellation from outside.** A timeout around a run loses its snapshot. A timeout for a node, when Torpor has one, will be inside the node and will give an error value.

## Open questions

- **Resume tokens.** A run id is the token now, and a caller that has it can resume the run. The run id is a random UUID, so a caller cannot guess it.
- **Authorization at resume.** A snapshot must hold the subject and the claims of the caller, and never the credentials.
- **Incremental delivery.** Response assembly must leave out a subtree that is pending. It makes the subtree null now.
- **Durable result codecs.** `Torpor.durable` finds the circe codec of each result type where the sources are composed. It is the last lookup that a given can change.
