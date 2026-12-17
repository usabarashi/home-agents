# ADR-0029: Web workspace editing

- Status: **Accepted** (development-only; repository tasks only)
- Date: 2026-12-15
- Source: User request for direct human coding from the web UI
- Deciders: User

> This ADR accepts a small text-file editor for a finished repository task. It is
> not a general IDE, a shell, a file manager, or a production authorization
> boundary.

## Context

ADR-0028 lets an operator send another instruction after a task finishes. Direct
human coding is a separate operation: the operator needs to inspect a task's
workspace, open a text file, change it, and save it without starting another Pi
attempt.

The task runner creates a per-task workspace only when the request supplies an
allowlisted repository. Tasks without a repository run in the shared
`HOME_AGENTS_WORKSPACE`. A file API over that shared directory would let one task
edit another task's files, so this slice excludes it.

A follow-up attempt and a save both mutate the same workspace. A check such as
"the task is terminal and has no live runner" is not sufficient if a follow-up can
start immediately after the check. The existing runner lifecycle has no shared
workspace lock, so this ADR adds one.

## Confirmed constraints

- The HTTP API remains canonical; the web client must not write files directly.
- The client never supplies an absolute host path. The server derives the
  workspace from the task and the configured workspace root.
- Only a terminal, non-interrupted repository task with no live runner is
  editable.
- The same workspace lock covers follow-up start, file read, and file save.
- Symlinks, hardlinks, FIFOs, devices, `.git`, traversal, absolute paths, and
  non-UTF-8 content are rejected.
- Saves are optimistic: a save must include the exact content the client loaded.
  A mismatch returns `409 file_conflict` and leaves the file untouched.
- Save output is a regular UTF-8 text file no larger than 96 KiB.

## Decision

Add three routes:

- `GET /v1/tasks/{task_id}/files?path=<relative>` lists one directory.
- `GET /v1/tasks/{task_id}/file?path=<relative>` reads one text file.
- `PUT /v1/tasks/{task_id}/file` with
  `{ "path": "...", "content": "...", "expected_content": "..." }` saves it.

The implementation:

- validates the relative path as components, rejects `.`/`..`/NUL/absolute
  paths/`.git` in any component, and traverses from an opened root directory
  with `openFdAt` and `O_NOFOLLOW`/directory flags;
- opens the final file with no-follow and non-blocking flags, rejects anything
  that is not a single-link regular file, and caps both reads and writes;
- decodes and encodes strict UTF-8 and rejects NUL bytes;
- opens the target once for verification, reads its content and mode from
  that descriptor, and writes a random-named temporary file in the verified
  parent directory; the temporary file stays mode 0600 until writing completes,
  then inherits the verified mode, is fsynced, and is renamed with `renameat`
  relative to the same directory descriptor; failed writes remove it;
- serializes saves with follow-up attempts through a per-task workspace lock;
- enumerates a directory through `fdopendir` on an independently opened verified
  descriptor and rejects more than 501 raw directory entries before filtering,
  limiting the visible listing to 500 entries without recursive walking.

The web UI adds a manual file-tree load, directory navigation, a text editor, a
save action, dirty state, and a conflict message. It keeps the editor content on
a failed or conflicting save and requires an explicit reload.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Use `listDirectory`/`writeFile` on a canonicalized path | Simpler, but leaves intermediate-directory symlink races |
| Allow editing the shared workspace | One task can modify another task's files |
| Allow editing while a runner is live | The runner and operator can overwrite each other |
| Use mtime plus size as the revision | Same-size writes in the same timestamp tick are not detected |
| Add a full Monaco/diff editor now | Larger client surface without settling the file boundary first |

## Consequences

- An operator can fix a small file and then ask the agent to continue from the
  same workspace and session.
- The API now has a write path for repository contents. It remains behind the
  development proxy and existing task access controls.
- The schema and task metadata do not change.
- A save cannot create, delete, rename, or move files, and cannot edit binary
  files. Those need separate decisions.
- The workspace lock is in-process. The API already requires a single process per
  database; multi-process editing is not supported.
- An external process can still change a file between the server's read and
  rename. The expected-content check narrows this window but does not provide a
  cross-process lock.

## Open questions

- Should the UI show diffs and let the operator accept only part of an agent's
  change?
- Should new-file creation, deletion, and rename be supported?
- Should a production deployment use a separate authenticated write service?
- Should the API expose an ordinary revision hash instead of sending the previous
  content twice?

## References

- ADR-0028, Web follow-up instructions
- ADR-0027, Security-first scope decisions
- `docs/http-api.md`
- `docs/web-ui.md`
