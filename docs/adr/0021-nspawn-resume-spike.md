# ADR-0021: nspawn resume spike

- Status: **Superseded** by ADR-0022
- Date: 2026-12-11
- Source: Implementation plan M5 (phase e)
- Deciders: User (on acceptance)

> This ADR records a spike. It does not change the nspawn runner, the
> resume endpoint, workspace retention, or the storage policy.

## Context

ADR-0013 confirms that a task can be resumed as a new attempt with the same
`task_id`. The local runner implements this, but the nspawn runner returns
`501 resume_unavailable` because workspace retention and helper
restart-after-stop are not designed (ADR-0018).

Resuming in nspawn requires two things to survive container destruction:

- the task workspace, so Pi and the resumed attempt see the same files; and
- the Pi session, so the new attempt continues the conversation rather than
  starting a new one.

M7's bind-mounted OptChat test showed that state can survive container
replacement, but it did not isolate Pi session-file resume from profile
memory. This spike isolates the session-file path.

## Confirmed constraints

- Containers are disposable; the same task may use a new container on resume.
- The workspace and session must live outside the container.
- A terminal attempt is immutable; resume creates a new attempt under the same
  task.
- A resumed attempt must acquire exclusive write access to the session before
  launch and retain it for as long as it can write.
- The spike must not change production services or expose credentials.

## Evaluation

### Method

- Pi 1.8.0 on a NixOS 26.11 x86_64 host, inside temporary nspawn containers.
- A host-backed directory was bind-mounted at `/state`, containing:
  - `/state/workspace` as the task workspace;
  - `/state/sessions` as the Pi session directory;
  - `/state/agent` with a temporary credential copy;
  - `/state/empty-sessions` for the negative control.
- The first container ran a headless Pi session in `/state/workspace` with
  `--session-dir /state/sessions` and stored a test marker.
- The first container was stopped and destroyed. A new container mounted the
  same `/state` directory.
- The new container attempted to continue the session by path, by session ID,
  and with `--continue`.
- A separate empty session directory was used as a negative control.
- The temporary container, credential copy, and state directory were removed
  afterwards.

### Results

1. **The session survived container replacement.** In the new container,
   `--continue` and `--session <session-id>` both resumed the earlier
   conversation from the same workspace. The session file grew from 6 to 8
   lines with `--continue`, and from 8 to 10 lines with the session ID. Both
   runs returned the stored marker.

2. **An absolute session path did not resume in the new container.** Running
   from the same workspace with `--session-dir /state/sessions --session
   /state/sessions/<file>` did not restore the earlier conversation. The model
   said no code had been provided, and the session file did not grow. The
   cause is not established; the path and the file were present and readable.

3. **The empty-session run did not return the marker.** A run using an empty
   session directory did not return the stored marker. This was a negative
   control; it does not prove what the model would answer from unrelated
   knowledge.

## Limitations

- The test used host bind mounts, not a managed volume or container-local
  persistent storage.
- It did not exercise the application's nspawn helper, systemd unit lifecycle,
  or the HTTP resume endpoint.
- It did not use OptChat profiles, so it isolates Pi session files but not the
  profile policy.
- The workspace was retained; workspace loss and repair behavior were not
  tested.
- One model provider was used, and the test did not exercise concurrent
  attempts or session locking.
- The reason an absolute session path fails while the session ID succeeds is
  unknown. Do not generalize the result beyond this Pi version and environment.

## Proposal

When nspawn resume is implemented, keep the following as proposals rather than
decisions:

- Retain the per-task workspace and a per-task Pi session directory on the
  host outside the container.
- Start the resumed attempt in a new container with the retained workspace
  mounted at the same path.
- Resume Pi by session ID (or an equivalent stable identifier), not by an
  absolute session path, until the path failure is understood.
- Verify that the session belongs to the task and recorded workspace before
  launching.
- Keep the nspawn runner at `501 resume_unavailable` until workspace cleanup,
  helper restart-after-stop, and one-writer exclusion are designed.
- The production storage location, mount mechanism, and cleanup policy
  remain open.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Resume by absolute session path | Works on the host runner, but failed in the nspawn test; cause unknown |
| Resume by session ID | Worked in the nspawn test, but requires storing or deriving the ID and validating ownership |
| Use `--continue` | Worked in the nspawn test, but selects the newest session rather than a known task session |
| Copy the session file into the new container | Requires a writable copy and a mapping back to the host; does not solve workspace retention |
| Keep returning `501` | Avoids an unverified resume path, but leaves nspawn resume unavailable |

## Consequences

- A fresh nspawn container can continue a Pi session when the workspace and
  session directory are retained and the session is selected by ID or
  `--continue`.
- The current local-runner path-based resume is not directly reusable for
  nspawn without explaining the path failure.
- Workspace retention, session retention, and helper restart policy remain
  open; no runner or API behavior changes in this spike.
- The next implementation must include a test that resumes across a destroyed
  container and rejects a missing or mismatched session.

## Open questions

- Why did `--session <path>` fail in the new container while `--session <id>`
  succeeded?
- Where should retained workspaces and session directories live, and when are
  they cleaned up?
- How should the helper restart a stopped task while excluding a second writer?
- What trusted record should bind the Pi session ID to the application task
  and workspace?
- Does the result hold for OptChat profiles and for a managed volume?

## References

- `docs/implementation-plan.md`, M5
- ADR-0013, startup restart policy
- ADR-0018, web task resume
- Pi session and CLI documentation

## Status note

Superseded by ADR-0022 for the implemented resume lifecycle. The spike remains historical evidence.
