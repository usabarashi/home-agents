# Web UI (development)

A development-only Elm client for the HTTP API. Production hosting, authentication, and remaining production screens are deferred.

See [`web/README.md`](../web/README.md) for build, test, and development-proxy commands.

## Layout and navigation

- Full-width shell with a collapsible sidebar and centered conversation column. The topbar contains sidebar toggle, Search tasks, and New task. Search tasks opens the task ID lookup pane.
- Sidebar shows a single-line Recent preview of loaded sessions with a colored state dot (state name exposed via tooltip/aria-label), truncated title, compact update time, and current-task highlight; New task and Tasks remain available.
- Desktop sidebar collapses completely and is restored from the top bar; narrow screens use an overlay drawer closed by Escape or the backdrop.
- The session list comes from `GET /v1/sessions` (cursor pagination); the selected task comes from `GET /v1/sessions/{task_id}`. Tasks are ordered unfinished-first, then by most recent update. The response includes `unfinished_count`, which drives the number badge on the browser tab favicon. The list and selected task are refreshed by polling every five seconds. Polling pauses while the browser tab is hidden and backs off after repeated failures; the client keeps at most the newest 5,000 log entries in memory.

## Task view and composer

- The task view shows the initial prompt once, a timeline of instructions and run cards, an Agent-like conversation parsed from logs, task actions, collapsible execution details/raw logs, and a Workspace section.
- The timeline is an instruction/run history, not an assistant transcript; the client does not fabricate assistant prose. The fixed resume prompt is shown as a resume event.
- Conversation items interleave user prompts, assistant `message_end` text, tool execution cards, and stderr events by timestamp; run completion markers separate attempts. Raw logs remain available in Task details.
- Logs load automatically when a task is selected: one initial page plus up to 19 follow-up pages of 1,000 entries (20 pages total). While logs remain ready, the five-second poll continues fetching entries after the current cursor. Selecting a task forces scroll to newest content for the initial log page; automatically loaded follow-up pages and running updates scroll only when the view is near the bottom, and transition to a terminal state forces the bottom.
- A sticky bottom composer sends `POST /v1/tasks/{task_id}/messages`; Command/Ctrl+Enter sends. It is usable while a task runs: sending an instruction interrupts the running attempt and starts a new attempt with that instruction. It keeps its draft until acceptance while staying on the same task; selecting another task clears an unaccepted draft and returning to the original task does not restore it.
- The task state, task ID, client, and Refresh control sit directly above the composer so they remain visible while the conversation is scrolled to the newest content; refresh errors appear in the same status area.
- The composer accepts an optional model for the next local attempt and up to 4 image attachments (PNG/JPEG/WebP, 4 MiB each, 8 MiB total) with removable chips. Terminal tasks can also Resume from Task details for a fixed continuation without an instruction.
- Creating, cancelling, resuming, sending follow-ups, and saving files are the only mutating operations. Resume and follow-ups support local and nspawn runners.

## Task creation

- Start from a single chat-like prompt form; optional repository (legacy allowlist ID or, with a GitHub broker/gateway, canonical GitHub URL), model, and timeout overrides live under Options.
- A blank timeout uses the server default; a value must be a positive integer ≤ 86400 (24 hours). This is a UI guardrail: the HTTP API accepts larger values and the runner clamps the effective timeout to 86400.
- CPU and memory overrides are not shown because the runner does not apply them.
- A blank repository uses the shared workspace. The creation form and follow-up composer accept up to 4 image attachments (PNG/JPEG/WebP, 4 MiB each, 8 MiB total) selected from the local file picker; run cards show thumbnails fetched from the attachment endpoint. Creation is development-only and bounded by the dev proxy's request rules.

## Workspace editing

For a terminal non-interrupted repository task, the Workspace section lists a directory (`GET /v1/tasks/{task_id}/files`), reads a text file (`GET .../file?path=...`), and saves with `PUT .../file` using the loaded content as `expected_content`.

- Listing, reading, and saving apply only to editable repository bindings; read-only broker/PR bindings return `409 workspace_read_only` and the shared workspace returns `409 workspace_not_editable` for these routes.
- Only regular UTF-8 text files up to 96 KiB are editable. `.git`, traversal, symlinks, hardlinks, FIFOs, devices, and non-UTF-8 content are rejected.
- Saves preserve file mode and are refused after a conflict (`409 file_conflict`). Uniform CRLF files preserve CRLF; mixed endings are normalized to LF with a visible editor notice.
- A retained draft remains available for copying or explicit discard even when the listing fails or the task is not editable.
- Unsaved edits block task switching, directory navigation, and follow-up submission.

UI labels use Task terminology; read routes retain the historical `sessions` name (`session_id == task_id`, ADR-0012).
