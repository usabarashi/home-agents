# ADR-0031: Web chat logs and model override

- Status: **Accepted** (development-only)
- Date: 2026-12-15
- Source: User request for Agent-like logs and a model selector in the composer
- Deciders: User

> This ADR adds a presentation layer for existing Pi logs and a per-follow-up
> model override for the local runner. It does not add a new conversation store.

## Context

The detail screen exposed raw JSONL log entries. The logs already contain
assistant `message_end` events, tool execution start/end events, and stderr. The
web client can present these as an Agent-like conversation without changing the
log format.

The bottom composer could send a follow-up instruction but had no model field.
The local runner takes a per-attempt `TaskSpec`, so the follow-up attempt can use
a different model. The nspawn helper currently starts Pi from a fixed
`nspawnModel` and does not carry a per-attempt model.

## Confirmed constraints

- Logs remain the source of truth; the UI does not invent assistant prose.
- Raw logs remain available for debugging.
- The composer remains terminal-only and keeps the existing dirty-file and
  duplicate-submission guards.
- Model override is optional. An empty field uses the task's existing model.
- The nspawn runner must not silently ignore a model override.

## Decision

- The web client parses loaded logs into assistant messages, tool cards, and
  stderr events. Attempt prompts and chat items are merged by timestamp; run
  completion markers are placed at `finished_at`. Assistant text comes from `message_end` content parts; tool
  cards come from `tool_execution_start`/`tool_execution_end`; `stderr` and error
  entries remain visible events.
- Logs are loaded automatically when a task is selected, up to 20 pages of
  1,000 entries. Raw log rendering is capped to the newest 200 entries.
- The composer includes an optional model text field. `POST
  /v1/tasks/{task_id}/messages` accepts `model` next to `prompt`.
- The API validates the model with the existing model rule. The local runner
  uses it for the new attempt through `TaskSpec`.
- The nspawn runner rejects a model override with `409
  model_override_unavailable`; it does not silently use the fixed container
  model.
- The override applies to the new attempt only and does not rewrite the stored
  task-level model.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Keep raw logs only | Simple, but not readable as an Agent conversation |
| Store a separate conversation transcript | More faithful chat history, but adds persistence and contract work |
| Pass a model through the nspawn helper protocol | Better parity, but requires a helper protocol and reconciliation change |
| Add a fixed model dropdown | Avoids free text, but requires a trusted model inventory endpoint |

## Consequences

- The web UI can display text/tool/error events in a chat-like thread.
- Auto-loading may fetch several thousand log entries for long tasks; raw log
  rendering is capped.
- The nspawn path remains without per-attempt model selection until its protocol
  carries the model.
- The task-level model is unchanged, so a later plain resume uses the task's
  original model.

## Open questions

- Should the helper protocol carry a per-attempt model?
- Should the UI expose a discovered model list instead of free text?
- Should assistant thinking be displayed or kept out of the conversation?

## References

- ADR-0028, Web follow-up instructions
- ADR-0030, Web conversation layout
- `docs/http-api.md`
- `docs/web-ui.md`
