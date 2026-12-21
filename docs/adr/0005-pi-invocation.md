# ADR-0005: Pi invocation contract

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-11-30
- Source: Implementation brief sections 5.1, 5.4, 5.5, and M1-0
- Deciders: User (on acceptance)

> The runner can execute tasks. A real Pi smoke test observed `agent_end`, `agent_settled`, exit code 0, and a succeeded task, but the final-message success rule is still unverified. This ADR records the current proposal; it does not settle JSON versus RPC mode. Local per-task session storage is implemented provisionally; nspawn session mounting is not.

> Implementation status (current): per-task Pi sessions are retained and mounted for nspawn resume (ADR-0022); local and nspawn resume are implemented. Success detection still uses exit code 0; the final-message rule remains unverified.

## Context

Phase (a) needs a local runner that starts Pi per task, streams output, observes completion, and supports cancellation and timeout. The implementation brief fixes the default model and the eventual session-persistence requirement, but not the exact Pi command line or session behavior.

## Confirmed constraints

- The initial inner agent is plain Pi Coding Agent.
- The default model is `opencode-go/deepseek-v4.1-flash`; each task may override it.
- Sessions must survive container disposal so they can be viewed and resumed later.
- Secrets must not be passed to Pi or the commands it starts. The phase (a) host-auth exception remains local and trusted.
- Completion is determined by the runner, not by blocking an MCP call.

## Proposal

- Invoke Pi once per task with `--mode json`, an explicit `--model` (task override or the default), and `-- @<prompt-file>` so the prompt content is not exposed in the process command line. The prompt file is created with mode 0600 for local tasks or in the private session directory for nspawn tasks and removed after the run.
- Do not pass `--no-session`. The local runner passes `--session-dir <logRoot>/pi-sessions/<task_id>` and `--session-id <task_id>`. The session directory survives the process and is reused by a resumed attempt. The nspawn runner does not mount a session directory yet.
- Resume sends a fixed continuation message to the existing session; it does not replay the original task prompt. The API opens candidates with no-follow and nonblocking flags, checks the opened descriptor for a regular file, and reads at most 4 KiB of header line; a FIFO or symlink cannot block or redirect the header read. For resume, the selected task directory is made read-only before Pi starts, so Pi cannot create a fresh transcript if the selected file disappears. Resume is refused when the API runs as root, because root can bypass that directory permission; this protects only the launch window and relies on Pi opening the selected path. The header session ID must match the task ID and its canonical cwd must match the task workspace.
- Store stdout and stderr as raw JSONL log lines. Parsing Pi events into steps and structured results is deferred until the real event contract is observed in M1-0.
- Rule (decision): success requires exit code 0 and a final assistant message; `agent_settled` alone is not success.
- M1-0 implementation gap: the current runner treats exit code 0 as the success candidate until the final-message event is verified.
- Pass only `PATH`, `AGENT_GH_OP_REF`, `HOME`, `LANG`, `LC_ALL`, `LC_CTYPE`, `TZ`, `TMPDIR`, `XDG_CONFIG_HOME`, `XDG_CACHE_HOME`, `XDG_DATA_HOME`, `XDG_STATE_HOME`, `SSL_CERT_FILE`, `SSL_CERT_DIR`, and `NIX_SSL_CERT_FILE` to the task process. Do not inherit the API server's full environment. `AGENT_GH_OP_REF` is only an `op://` item reference, not a token or other secret; Pi's host wrapper needs it to select the configured GitHub credential item.
- Set UTF-8 on the child's stdout and stderr handles.
- Let the runner own timeout, cancellation, process-group cleanup, and the concurrency limit.
- Keep process launch and stop behind `RunnerSpawn` and `RunnerStop` seams so phase (b) can replace the local process and its cleanup with an nspawn launcher.
- Require `RunnerTarget` wait actions to be idempotent; custom spawners should use `memoizeWait`.
- Require `runnerWorkspaceRoot`; there is no implicit current-directory default.
- The runner emits `AgentReady` at process start; it does not wait for a separate Pi readiness signal. The smoke test did not establish that process start or `agent_settled` means Pi is ready to accept requests.
- Validate that the task working directory exists and stays under the configured workspace root.
- Assume one runner instance owns a task log root. Recovery and append use the same per-runner log lock; multiple runners sharing one task and root are unsupported until the API enforces task ownership.

## M1-0 smoke observation

- Pi version: 1.7.0 for the initial smoke test.
- A read-only task through MCP → adapter → API → Pi reached `succeeded` with exit code 0 and no changed files.
- Observed events included `agent_end` and `agent_settled`.
- The runner still treats exit code 0 as the success condition. The final assistant-message rule and whether `AgentReady` means Pi can accept requests remain unverified.
- Pi 1.8.0 local probes: two separate processes with the same cwd, `--session-dir`, and `--session-id`; the second process read a token from the first session. With an intended session and a newer unrelated session in the same directory, a third process using the intended ID read the intended token and left the unrelated file hash unchanged. This verifies local session selection and reuse, not nspawn or interrupted-process recovery.

## Known limitations

- Process-group cleanup uses the PGID captured at spawn. If the group exits and the PGID is reused before cleanup, a late signal could target an unrelated group; cleanup is immediate but this is not fully eliminated.
- A process that calls `setsid` and leaves the captured process group is not reliably reachable by group signals. On Linux the local runner additionally signals currently discoverable descendants, but a double-forked daemon that is reparented before cleanup can still survive.
- After a runner restart, a surviving process may no longer have a live runner slot. Cancellation reconciles the task state to `cancelled` but cannot kill a detached survivor; durable process ownership and cleanup are deferred.
- Workspace path components must be trusted during launch. Canonicalization followed by spawn leaves a TOCTOU window if a component is replaced concurrently; directory-handle-based binding is deferred.
- A `LogWriter` is per runner. Two live runners sharing one log path are unsupported; sequential restart is the only supported handoff.
- Missing-handle spawn returns a `RunnerTarget` to `runStarted`, which stops and waits it synchronously; there is no detached cleanup worker.
- Readiness-file tests assume the runner captured the process group before the parent exits; they do not prove capture.
- Local-spawn setup-failure cleanup stops and waits synchronously under an uninterruptible mask so the concurrency slot is held until reap; the wait is in a finally block, so a stop failure still waits. If the child cannot be made to exit, the worker cannot be cancelled.

## Open questions

1. Is `--mode json` or `--mode rpc` the right integration for cancellation and terminal-state detection?
2. Local per-task session storage is implemented under the log root. Where should nspawn store sessions, and when should they be loaded, exported, or deleted?
3. What exact output proves success for the target Pi version?
4. Resolved for now: prompts are passed through a private `@file` argument so they are not visible in `/proc/<pid>/cmdline`. Whether a future Pi version should accept prompts over stdin or RPC remains open.
5. What are the supported Pi versions and their breaking-change policy?

## References

- `docs/adr/0004-github-token-and-resource-defaults.md`
- `backend/src/HomeAgents/Runner.hs`
- Pi CLI and RPC documentation

## Acceptance scope (ADR-0027)

Accepted for the current Pi invocation behavior. The final-assistant-message success rule remains a policy that the runner does not yet enforce: an exit-zero task can still be marked `succeeded` without a final assistant message.
