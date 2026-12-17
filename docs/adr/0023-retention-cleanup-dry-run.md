# ADR-0023: Retention cleanup dry run

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-13
- Source: Implementation plan M5 (phase e); ADR-0022
- Deciders: User (on acceptance)

> This ADR records a security-first first step for reclaiming retained
> workspaces and sessions. It adds a read-only operator report. It does not
> authorize deletion and does not provide an automatic cleanup path.
>
> Implementation status (current): the read-only report, explicit single-task
> deletion/recovery (ADR-0025/0026), and local audit/audit-prune commands are
> implemented in `home-agents-cleanup`; automatic TTL deletion remains
> prohibited and deployment audit verification remains required.

## Context

ADR-0022 retains a stopped task's workspace and Pi session so a later resume
can continue the same task. Retention is currently unbounded: a stopped task
keeps its artifacts until an operator destroys it. That leaves disk usage and
stale sensitive data without a defined lifecycle.

The existing destroy path is not a retention policy. It is a targeted,
runner-aware operation that requires the helper state to permit deletion. A
launch record is not rewritten when a task stops; the verified resume state is
the stop authority. A valid stopped resume state with a `Running` launch record
is therefore expected, while a `Creating` launch record remains excluded. A
cleanup policy must not turn an incomplete or ambiguous state into a deletion.
In particular, a resume and a cleanup can race: checking `Stopped` and then
deleting is not sufficient. A delayed resume request, a pending stop, a claim,
a fence, or a failed state write can all make the evidence stale.

## Decision

### Scope

- Retention cleanup is disabled by default. There is no timer, service, HTTP
  endpoint, MCP tool, or automatic deletion in this slice.
- The first implementation is the operator-only command
  `home-agents-cleanup`. It is a dry-run report. `--apply` is rejected.
- The command reports candidates and exclusions; it does not delete, rename,
  or modify task files.
- Installing or running the command is not authentication or authorization.
  The report is intended for a host administrator who already has access to the
  helper root.

### Candidate policy

The command reports a task as a candidate only when all of the following are
observed:

- the task directory is a real directory, not a symlink;
- the launch record is valid and names the same task;
- the resume state is valid;
- `resumeStoppedGeneration` and `resumeCurrentGeneration` equal the launch
  generation;
- `resumeStopPending` is absent;
- there are no resume claims and no fences;
- no resume launch marker exists;
- the session directory is a real directory;
- `resumeStoppedAt` is present, not in the future, and at least as old as the
  requested TTL.

Task discovery combines workspace entries with task IDs found in the state and
session directories, so an orphan whose workspace is gone remains visible as
`workspace_missing`. Before reporting a candidate, the command acquires a
shared read lock on the existing task lock file and re-reads the state. It does
not create a lock file: a missing lock is `lock_missing`, contention is
`lock_busy`, and unsafe or unreadable lock files are `lock_unsafe` /
`lock_error`. The timestamp and eligibility conditions must still match after
the lock is acquired.

A task is excluded, with a stable reason, for every missing, invalid, unsafe,
or ambiguous piece of evidence. An unknown state is never assumed safe.

The command uses the durable `resumeStoppedAt` value recorded atomically with
the stop transition. The timestamp is taken after the stop is verified, so it
is slightly later than the physical stop; this makes retention slightly
conservative. It is still only dry-run evidence: it does not authorize
deletion, and a later deletion path must revalidate it under the same lock.

### Read boundary

The helper root and its task state are security-sensitive. The report:

- requires an absolute workspace root supplied by the operator or
  `HOME_AGENTS_HELPER_WORKSPACE_ROOT`;
- opens the root and each child relative to an already-open directory descriptor
  with `O_NOFOLLOW`;
- checks the opened object with `fstat` and accepts only regular files or
  directories;
- never follows symlinks;
- opens FIFOs and other special files non-blocking and rejects them;
- caps state-file reads at 64 KiB;
- does not read workspace contents or session file contents;
- emits only names, generation numbers, timestamps, and fixed reason codes; it
  does not emit prompts, logs, session contents, credentials, or raw exceptions.

On Linux, directory enumeration uses `/proc/self/fd/<fd>` for the already-open
root. The macOS development fallback enumerates the root path because fdesc
does not provide directory streams; the helper itself is Linux-only.

A per-task inspection error is reported and makes the command exit with status
1. Ordinary exclusions exit with status 0.

### Deferred deletion requirements

Enabling deletion requires a separate decision and at least:

- a protected stop timestamp (now recorded, but deletion must revalidate it);
- a durable `Deleting` / `Deleted` record that survives a crash;
- a lock shared with resume and destroy;
- rejection of delayed or retried resume requests after deletion starts;
- path-safe recursive deletion without following symlinks or crossing mount
  boundaries;
- owner and identity checks immediately before deletion;
- an explicit administrator authorization and audit record;
- tests for concurrent resume, delayed requests, process death during deletion,
  symlink replacement, mount boundaries, and repeated cleanup.

Fenced attempts, `Unknown`, `Claimed`, `Started`, pending stops, and failed state
writes are outside normal retention cleanup. They need a separate reconciliation
design.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Automatic TTL deletion now | Reclaims disk without operator action, but has no durable stop time or deletion state and can race with resume |
| Delete only workspace and keep session | Smaller data loss, but leaves the sensitive conversation and does not reclaim the full task |
| Use directory mtime as the authoritative stop time | Simple, but backups, restores, and later writes can change it |
| Expose cleanup over HTTP/MCP | Convenient, but expands the privileged deletion surface and needs authentication and audit first |
| Keep unbounded retention | Safe from accidental deletion, but continues accumulating sensitive data |

## Consequences

- Operators get visibility into retained artifacts without a new deletion
  surface.
- The report can safely run before any deletion implementation exists.
- A candidate is not a deletion authorization. The durable evidence and locking
  required for deletion remain unimplemented.
- The 30-day default TTL in the command is a reporting default, not an enabled
  retention policy. The feature default remains disabled.
- Retention of logs is not addressed by this command.

## Open questions

- What is the final default TTL?
- Should deletion be exposed only as a CLI, or as a privileged helper operation?
- How should a fenced attempt be reconciled before its artifacts can be
  reclaimed?
- What audit sink and retention period apply to cleanup actions?
- Should a successful cleanup remain visible in session history after the
  workspace and session are gone?

## References

- `docs/implementation-plan.md`
- ADR-0022, nspawn resume lifecycle and retention
- ADR-0013, startup restart policy

## Acceptance scope (ADR-0027)

Accepted for the read-only cleanup dry run. TTL is a candidate filter only; automatic deletion is not adopted.
