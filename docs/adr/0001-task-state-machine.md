# ADR-0001: Task state machine

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-11-30
- Source: Implementation brief sections 5.1, 8.1.1, and 9 (pre-holiday and phase e)
- Deciders: User (on acceptance)

> This is a draft. State names, transitions, and the relationship between parallel tasks and pi-optchat profiles are unconfirmed. Restart option A is confirmed by ADR-0013. Even if the implementation uses this draft, keep it `Proposed` until the remaining items are confirmed.

## Context

`start_task` returns a task ID immediately. `get_status` is polled for progress and results. `cancel_task` stops a running task. Each task runs in a disposable environment (nspawn by default), and only the session is persisted outside.

The state machine is the shared vocabulary for the HTTP API, MCP, the web UI, persistence, and the runner. If it is ambiguous, the meaning of `get_status`, the completion of cancellation, and post-restart consistency are all ambiguous.

## Confirmed constraints

Settled by the implementation brief and source memo:

- `start_task` returns a task ID without waiting for the environment to start.
- Completion is checked by polling (`start_task` plus `get_status`), not by a blocking MCP tool.
- `cancel_task` stops a running task.
- Containers are disposable. The session (conversation, intermediate state, artifacts) is persisted outside.
- Resuming much later starts a new container with the same `task_id` and loads the branch and conversation history.
- Restart behavior follows ADR-0013: attempts that were live at API startup become `interrupted`; they are not resumed automatically.
- The relationship between parallel tasks and pi-optchat profiles is undecided. Whether to adopt pi-optchat is also undecided.
- Encoding state transitions in types is one reason for choosing Haskell and Elm.

## Proposal

Everything below is a proposal, not a decision.

### 1. Terms

- **task**: A unit of work requested by the user. Identified by `task_id`. The persistence unit.
- **attempt**: One launch of an execution environment. A task can have multiple attempts over time (for example, on resume).
- **step**: A short string describing the current activity inside an attempt (for example, the running tool). Separate from state.

`attempt` does not appear in the source memo. It is proposed to distinguish resume (same `task_id`, new container) from host restart. Whether to adopt it is up to the user.

**State means the state of an attempt.** The API reports the current attempt's state as the task state. Without this distinction, the immutability of terminal states conflicts with "resume with the same `task_id`".

### 2. States (of an attempt)

| State | Meaning | Terminal | Basis |
| --- | --- | --- | --- |
| `queued` | Request accepted; the environment has not started | No | Proposal (models waiting for `max_concurrency`) |
| `starting` | The environment and agent are starting | No | Proposal |
| `running` | The agent is working | No | Proposal |
| `cancelling` | Cancellation accepted; teardown in progress | No | Proposal (represents completion of `cancel_task`) |
| `succeeded` | Completed normally | Yes | Proposal (success detection below) |
| `failed` | Startup failure, abnormal exit, timeout, or other failure | Yes | Proposal |
| `cancelled` | Cancellation completed | Yes | Proposal (`cancel_task` itself is settled) |
| `interrupted` | The environment was lost, for example after a host restart | Yes | Proposal (restart behavior is undecided) |

- These names are shared by the API, logs, and Elm types.
- `failed` and `interrupted` are separate so that a user or code failure is not confused with an infrastructure interruption. An alternative folds `interrupted` into `failed` plus a `reason` (alternative A).
- Timeout is proposed as `failed` plus `reason = "timeout"` rather than its own state, to keep the state set small. Not confirmed.

### 3. Transitions

```text
                 dispatch              ready
  (accept) ──> queued ──> starting ──> running ──(normal)──> succeeded
                  │           │           │
                  │           │           └──(error/timeout)──> failed
                  │           │
                  └───────────┴──(cancel)──> cancelling ──(teardown done)──> cancelled
                                     │
                                     └──(teardown failure)──> failed

  starting/running/cancelling ──(host restart detected)──> interrupted
```

| Transition | Trigger | Guard / note |
| --- | --- | --- |
| (none) → `queued` | `start_task` accepted | May move directly to `starting` when a concurrency slot is free |
| `queued` → `starting` | Runner starts the environment | When a concurrency slot is acquired |
| `starting` → `running` | Agent is ready | Readiness detection is verified in M1-0 |
| `running` → `succeeded` | Normal completion | Exit code 0 and a final result. See below |
| `queued` / `starting` / `running` / `cancelling` → `failed` | Startup failure, abnormal exit, timeout, teardown failure | Whether queue timeout is included is undecided |
| `queued` / `starting` / `running` → `cancelling` | `cancel_task` | If already terminal, 409 (ADR-0002) |
| `cancelling` → `cancelled` | Teardown complete | Includes reaping child processes and containers |
| `starting` / `running` / `cancelling` → `interrupted` | Startup reconciliation | Every API startup, not only host boot. No automatic resume (alternative B) |
| Terminal → anything | None | A terminal attempt is immutable. Resume creates a new attempt |

- Cancelling a `queued` attempt can go directly to `cancelled` because no environment exists. Going through `cancelling` keeps the API shape uniform. Not confirmed.
- Cancellation targets the task's current attempt at the time the request is processed. The response identifies that attempt. A retry targets the then-current attempt; pinning a specific attempt would require an optional `attempt_id` request field (proposal, ADR-0002).
- **Resuming a task**: When the user resumes a task whose current attempt is terminal, create a new `queued` attempt. Only the task's current attempt changes; the previous attempt's terminal state is not rewritten. This is a task-level operation outside the attempt state machine.
- Every transition is written to JSONL as an event containing `task_id`, `attempt_id`, `from`, `to`, `reason`, `at`, and the requesting client label.

### 4. Success detection (`succeeded`)

Pi's exit code alone may not prove success (model error, tool failure, truncated run). The M1-0 spike must establish the terminal events and exit behavior of the target Pi version in `--mode json` and `--mode rpc`. Candidate rules:

1. Exit code 0 and a final assistant message exists.
2. Exit code 0 and an `agent_settled`-equivalent event was received. `agent_settled` only means "Pi will not continue automatically"; it is not proof of success.
3. Prefer an explicit terminal record if the wrapper provides one.

- Under every rule, a non-zero exit code means `failed`.
- If output is truncated, or the runner cannot observe a terminal event before the child disappears, use `failed` or `interrupted`, never `succeeded`.
- Do not infer success from the presence of JSONL logs alone.

### 5. Host restart behavior (option A confirmed; other details proposed)

| Option | Behavior | Pros | Cons |
| --- | --- | --- | --- |
| A (confirmed by ADR-0013) | Mark attempts that were live at startup as `interrupted`. Do not resume automatically. A user-initiated resume creates a new attempt | No duplicate side effects. Conversation and artifacts remain | The task appears stopped until the user resumes it |
| B (rejected) | Resume automatically at start | No user action required | The same tool calls may run twice. Requires idempotency guarantees |
| C (rejected) | Treat them as `failed` and resume as a new task | Fewer states | Infrastructure interruption is mixed with task failure. `task_id` continuity is lost |

- ADR-0013 accepts option A for every API startup, not only host boot.
- **Superseded by ADR-0013.** The liveness-probe rule below is retained as historical proposal text. Startup currently marks live attempts `interrupted` without probing or stopping an old environment; it is not a cleanup guarantee.
- Historical detection candidate: at host boot, reconcile only attempts in states that expect a live environment (`starting`, `running`, `cancelling`). For each, check whether the attempt's runner is alive, either as a host process or inside its container (for example by an exec or health probe). Container status alone is not sufficient unless its lifecycle is guaranteed to match the runner's. Do not mark `queued` attempts as interrupted merely because no environment exists, and do not treat a stopped or retained container/rootfs as live. Mark the attempt `interrupted` only if the runner is confirmed absent or exited. If the probe is inconclusive (timeout or transient error), leave the attempt unchanged and retry reconciliation. Do not infer liveness from a heartbeat or last-updated timestamp alone.
- Queued attempts remain queued and are not dispatched after restart (ADR-0013). Automatic recovery remains an open policy. Cleanup of stopped or retained containers is a separate policy.
- Resume follows the settled direction: start a new container with the same `task_id` and load the branch and conversation history. Record it as a new attempt.
- A crash of only the runner or Pi process, without a host restart, is proposed as `failed`. Whether to distinguish it from a host restart is undecided.

### 6. Parallel tasks and pi-optchat profiles (undecided)

pi-optchat allows only one Pi to open a profile at a time. If it is adopted, parallel tasks need a profile policy.

| Option | Behavior | Pros | Cons |
| --- | --- | --- | --- |
| P1 | Fresh profile per attempt (`attempt_id`); no reuse across resume | Parallel-safe. No stale context from a prior attempt | Resume does not continue the profile conversation. Many profiles |
| P2 | Share a main profile and use subagents | One continuous conversation | Requires write exclusion. Implementation is complex |
| P3 | Reuse one profile per task (`task_id`) across attempts | Conversation continues on resume. Parallel tasks stay separate | The profile is locked while an attempt runs; resume and parallel attempts need explicit exclusion |

- P1 or P3 is the recommended candidate. The choice is fresh context per attempt versus continuity per task. However, adopting pi-optchat is itself undecided, so do not make a profile a required field of the state machine.
- If adopted, an optional internal `profile_key` on an attempt is one option. Do not expose it in the API. Not confirmed.
- `max_concurrency` limits parallelism (ADR-0004). If pi-optchat is adopted, profile exclusion is designed separately.

### 7. Representation and persistence

- Haskell uses a closed sum type (`TaskState`). Elm types are generated from the Servant API type (M6).
- Persist state as a string. Keep a mapping when names change. An unknown stored value is a data-integrity error; do not silently map it to `failed` or another state.
- Timestamps are UTC RFC 3339. Proposed fields: `created_at`, `updated_at`, `started_at`, `finished_at`.
- Log sequence numbers are owned by the store and reconstructed from JSONL when logs are loaded. An incomplete final JSONL line is ignored and truncated before appending.
- Failure reasons are a closed `FailureReason` type with `startup_error`, `agent_error`, `timeout`, `teardown_error`, and `internal_error`. User cancellation is represented by the `cancelled` state, not a failure reason. Additional details are not modeled yet. A host restart is represented by `interrupted`; `host_restart` becomes a reason only if `interrupted` is folded into `failed`. Not confirmed.

### 8. Model checking

`specs/TaskStateMachine.tla` models attempts per task, the current attempt, started and finished flags, cancellation requests, resume, and host restart. TLC checks the following:

- `TypeOK` and `CurrentExists`.
- `PastAttemptsTerminal`: an attempt becomes non-current only after reaching a terminal state.
- `NoOtherActive`: no non-current attempt remains active.
- `FinishedOnlyTerminal` and `TerminalFinished`: finish flags match terminal states.
- `StartedOnlyAfterDispatch`: started flags appear only after dispatch.
- `InterruptedImpliesStartedOrCancel` and `NoQueuedInterruptStable`: interruption requires a started attempt or a cancellation request, and a direct `queued`-to-`interrupted` transition is rejected.
- `TerminalStable`: a terminal attempt state never changes on a later step, including resume.
- `CancellingImpliesCancelRequested` and `CancelledImpliesCancelRequested`: cancellation states require a request.
- `Live`: a `cancelling` attempt eventually reaches a terminal state under weak fairness of teardown.

The default configuration uses two tasks and three attempts; the small configuration uses one task and two attempts. Run `scripts/check-tla.sh` or `scripts/check-tla.sh specs/TaskStateMachine.small.cfg`. `nix flake check` and CI run the same TLA+ suite: the small model, trace replay, and mutation checks. `nix flake check` builds the Haskell package without running its tests (`doCheck = false`); CI runs `cabal test all`.

`scripts/check-tla-traces.sh` dumps the small state graph, converts each labeled action edge into a JSONL trace, and replays those traces through the Haskell store and `applyTaskEvent`. This checks sampled TLC transitions against the implementation; it is not a full refinement proof. Trace replay also verifies that a resume leaves the previous attempt's state unchanged.

`scripts/check-tla-mutations.sh` injects a direct `queued`-to-`interrupted` transition and a resume that rewrites a terminal attempt, and verifies that TLC rejects both. This confirms that `NoQueuedInterruptStable` and `TerminalStable` are not vacuous.

The model is design-level. It does not prove that the Haskell store or runner conforms; Haskell tests and trace replay remain necessary. Timeouts, process behavior, and log storage are outside the model.

## Alternatives

- A minimal state set (`queued` / `running` / `done` / `error`). Simpler API, but cancellation completion, interruption, and timeout become indistinguishable.
- Fold `interrupted` into `failed` plus `reason`. Fewer states, but infrastructure interruption looks like task failure.
- Drop attempts and make `task_id` one-to-one with an execution environment. Resume would require a new `task_id`, which conflicts with the settled "resume with the same `task_id`" direction.

## Consequences

- Under this proposal, `get_status` reports the current attempt's state. Whether to include `attempt_id` in the response is an ADR-0002 question.
- An explicit resume path in the web UI and MCP remains M5/M6 work.
- State names become part of the API. Confirm them while this ADR is still `Proposed`.

## Open questions

1. Are these eight state names right? Should `interrupted` be separate, or folded into `failed` plus `reason`?
2. Resolved by ADR-0013: option A. If automatic resume is revisited, how is side-effect idempotency guaranteed?
3. Is "exit code plus final message" the right success rule? Which Pi events are authoritative? (Pending M1-0.)
4. Should timeout be `failed` plus `reason`, or a separate state?
5. Should attempts be adopted? If so, should the API expose the relationship between `task_id` and `attempt_id`?
6. If pi-optchat is adopted, which profile option (P1, P2, or P3)? Should `profile_key` live in the state machine?
7. Should cancelling a `queued` attempt go through `cancelling`, or directly to `cancelled`?
8. Should queued time have a limit? The brief does not define one; adding it would be a new requirement and needs discussion.
9. At boot, should `queued` attempts remain queued, be re-dispatched, or fail? What cleanup applies to stopped or retained containers?

## References

- Implementation brief sections 5.1, 5.5, 8.1.1, and 9
- `docs/implementation-plan.md`, M1 and M5
- ADR-0002 (API contract), ADR-0004 (concurrency and resources)

## Acceptance scope (ADR-0027)

Accepted as the current task-state contract. The pi-optchat profile choice is not adopted (ADR-0010).
