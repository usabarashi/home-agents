# ADR-0032: Web task URLs

- Status: **Accepted** (development-only)
- Date: 2026-12-15
- Source: User request to open a task by URL
- Deciders: User

> **Update:** The UI Project concept and project selection/pages described below
> have been removed; this ADR remains historical for task URL routing.

> This ADR adds client-side routing for task detail pages. It does not change the
> HTTP API or add server-side task rendering.

## Context

The Elm client used `Browser.element`, so every task was reached from the root
page. A task could not be bookmarked, shared, reloaded, or opened in a new tab.
The production nginx configuration already serves unknown paths from
`index.html`, and `elm/url` is already a dependency.

## Confirmed constraints

- The HTTP API remains the source of task data.
- A task URL directly loads `GET /v1/sessions/{task_id}`; it does not require the
  task to be present in the currently loaded Recent tasks page.
- Invalid task IDs must show an explicit error and keep the URL for correction.
- Browser back/forward must update the selected task and clear stale task state.
- A late response for an old task must not overwrite the current route.
- The development server must not disguise missing static files as the SPA.

## Decision

Use `Browser.application` with the single route `/tasks/<task-id>`.

- `/` shows the task list.
- `/tasks/<task-id>` loads that task detail directly.
- Task selection, project selection, Task ID lookup, and successful task
  creation push the task URL. Re-selecting the current task does not add a
  duplicate history entry.
- `onUrlChange` applies the route using the same `loadSession` path. `onUrlRequest`
  sends internal links through `pushUrl` and external links through `Nav.load`.
- An invalid task ID sets the existing invalid-ID error state.
- The dev server serves `index.html` only for `/tasks/<single-segment>` GET/HEAD
  requests; unknown static files and API paths remain 404.
- nginx already serves the SPA fallback in production.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Query parameter `/?task=<id>` | No routing, but weaker sharing semantics and less clean URL |
| Hash route `/#/tasks/<id>` | No server fallback needed, but less conventional |
| Server-side task rendering | Requires a new server route and HTML renderer |

## Consequences

- Task detail pages can be bookmarked, reloaded, and opened in new tabs.
- The page title includes the task ID.
- Client routing now has a route parser and URL-feedback loop to test.
- When an unload guard rejects a browser history navigation, the client restores
  the current task URL with `replaceUrl`; because `Browser.application` does not
  expose history travel direction, that rejected history entry is replaced.
- Production nginx requires the existing `try_files` fallback; no new server
  change is needed.

## Open questions

- Should project pages also have URLs?
- Should task creation or logs have deep links?
- Should the URL include an attempt ID for historical attempts?

## References

- ADR-0030, Web conversation layout
- `docs/web-ui.md`
