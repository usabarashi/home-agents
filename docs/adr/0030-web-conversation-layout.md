# ADR-0030: Web conversation layout

- Status: **Accepted** (development-only)
- Date: 2026-12-15
- Source: Cursor Agent UI reference and user request
- Deciders: User

> **Update:** The UI Project concept described below (sidebar project grouping,
> project selection, project header/title, repository filtering, and the topbar
> repository/General group title) has been removed. Repository remains task
> metadata; this ADR remains historical for the other layout decisions.

> This ADR changes the presentation of the development web client. It does not
> add a conversation store, live steering, or a new project model to the API.

## Context

The task inspector exposed the task state, attempts, files, and logs as a
collection of sections. The Cursor Agent reference uses a project-oriented
sidebar, a centered conversation column, a persistent bottom composer, and a
top bar when the sidebar is hidden.

The backend has no stored assistant transcript. Attempts store the instruction
that started them, their state, and timing; the task stores its initial prompt.
The UI must not invent assistant prose or project descriptions.

## Confirmed constraints

- The HTTP API remains the source of execution truth.
- A project is a display grouping by repository value returned by the API
  (canonical GitHub URL for broker/gateway tasks; allowlist ID for legacy
  tasks). It is not a new persisted resource and does not imply a shared
  workspace or session.
- Tasks without a repository are grouped as `General`.
- The composer targets the selected task only. It must not reuse a draft or a
  response across tasks.
- Follow-up submission remains terminal-only. The composer is visible while a
  task runs but disabled with an explanation.
- Unsaved file edits continue to block task switching, project switching,
  directory navigation, and follow-up submission.
- The shell remains full-width; only the conversation content column is
  centered and width-limited.
- Sidebar collapse on desktop hides the sidebar completely. A top-bar control
  restores it. Mobile keeps the overlay drawer.
- Prompt, log, file, and project text is rendered as text, not HTML.

## Decision

Use a conversation-style presentation built from existing API data.

- The left sidebar lists projects derived from loaded session repositories,
  recent tasks in the selected project, and the existing New task, Recent tasks,
  and Task ID lookup controls.
- Selecting a project loads its latest loaded task, or opens the filtered task
  list when the project has no loaded task.
- The main pane has a top bar with the sidebar control, lookup, project title,
  and New task action.
- The selected task shows a project header, the initial prompt once, a timeline
  of additional instructions and run cards, task actions, collapsible execution
  details and logs, and the workspace editor.
- A sticky composer at the bottom sends the next instruction. It displays the
  reason when disabled.
- The fixed resume prompt is shown as a resume event, not as a new user message.
- Run cards use attempt state and timing. The current attempt may show the task's
  current changed files; earlier attempts do not claim those files as their own.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Keep the sectioned inspector | Easier to scan technical fields, but does not support the requested conversation workflow |
| Add a stored conversation model first | More faithful chat history, but requires a new persistence and API contract |
| Treat each task as a project | Avoids grouping, but makes the project sidebar misleading |
| Hide the composer while running | Simpler, but loses the persistent composer affordance |

## Consequences

- The UI is closer to the requested agent workflow without changing execution
  semantics.
- The project list is derived from the currently loaded session page; it is not
  a complete project inventory.
- The timeline is an instruction/run timeline, not an assistant transcript.
- Live steering, SSE, and diff review remain separate work.
- The top bar is a new focus target for restoring the sidebar.

## Open questions

- Should projects become a first-class persisted resource?
- Should assistant responses be stored and shown as conversation messages?
- Should the composer support attachments, model selection, or task creation?

## References

- ADR-0028, Web follow-up instructions
- ADR-0029, Web workspace editing
- `docs/web-ui.md`
