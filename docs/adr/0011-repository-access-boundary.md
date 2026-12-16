# ADR-0011: Repository access boundary

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-07
- Source: Repository preparation discussion; ADR-0002 and ADR-0008
- Deciders: User (on acceptance)

> The user confirmed the policy "read broadly, write narrowly" and that the boundary must be enforced outside the agent. The request fields, allowed hosts, authentication, and push behavior remain unconfirmed.
>
> Implementation status (current): the legacy allowlist checkout path remains for trusted local configurations. GitHub broker/gateway modes instead accept an optional canonical GitHub URL (`https://github.com/<owner>/<repo>`) and resolve/check out through the broker or gateway; `research_repository` is still rejected. GitHub writes are available only through the default-off broker/gateway write paths behind explicit gateway policy; manual publication, merge, and existing-PR updates require operator approval, while the explicit Task `publication.mode = "create_draft_pr"` flow auto-approves only its own persisted automatic publication subject to gateway policy (ADR-0033/0034). Checkout remains synchronous inside `POST /v1/tasks` with a 30-second repository slot wait.

## Context

`start_task` currently accepts a `repository` string, but the application records it without checking it out. The local runner runs every task in the configured workspace, and the nspawn helper creates an empty per-task workspace. Pi therefore cannot reliably work on a named repository yet.

The repository is both a data source and, for write tasks, a credential-bearing destination. Accepting an arbitrary URL would allow SSRF, private-network access, credential leakage, and unintended writes. Relying on the agent's prompt or tools to respect a read/write distinction would not be an enforcement boundary.

## Confirmed constraints

- Read access may be broad, but only to explicitly permitted public sources.
- Write access is narrow and limited to configured repositories.
- The restriction is enforced by the API, MCP adapter, workspace preparation, runner selection, and egress path, not by Pi's prompt.
- Checkout happens outside the agent. The agent receives a prepared working directory.
- Credentials and upstream tokens never enter the task container or task logs.
- The local runner remains limited to trusted local repositories. Untrusted repository contents require the nspawn path.
- No automatic push or merge. A push path requires a separate explicit decision.

## Proposal

### 1. Separate read and write requests

Use distinct request fields rather than a single mode flag:

| Field | Meaning | Default |
| --- | --- | --- |
| `repository` | ID from the configured write allowlist | none |
| `research_repository` | Canonical public repository URL for read-only research | none |

The two fields are mutually exclusive. The MCP tools expose the same distinction. The outer agent chooses the field, but the server enforces which operations are possible.

### 2. Read-only research

- Accept only a canonical `https://github.com/<owner>/<repo>` URL.
- Do not accept `git@`, `ssh://`, `file://`, IP addresses, credentials in the URL, query strings, fragments, or arbitrary hosts.
- Clone without credentials, with submodules, hooks, and LFS disabled.
- Use a per-task workspace and the nspawn runner.
- Do not pass host Pi authentication or GitHub credentials.
- Keep outbound access limited to the LLM egress path; the task cannot push.
- Treat the checkout and any code or tests it contains as untrusted.

### 3. Write tasks

- `repository` is an allowlist ID; the client cannot supply the URL.
- The server maps the ID to a configured canonical URL.
- Clone host-side into a per-task workspace.
- Credentials stay outside the workspace and container.
- Push, if enabled later, goes through the egress path and is limited to a task branch. The default branch and merges are out of scope.
- The local runner only accepts repositories marked trusted.

### 4. Preparation and cleanup

- Validate the request before Pi starts.
- Reject unknown IDs, unsupported URLs, and read requests on a local runner.
- Create a fresh per-task directory; never reuse a directory containing another task's checkout.
- Clone with depth 1 and a fixed environment that disables user and system Git configuration.
- Do not recurse into submodules or run repository hooks.
- A clone or validation failure ends the task before Pi starts.
- Retention and cleanup are configurable; they are not settled here.

### 5. Enforcement points

| Boundary | Enforcement |
| --- | --- |
| Request shape | API and MCP schemas; read/write fields are mutually exclusive |
| Read host | Configured public-host allowlist and canonical URL validation |
| Write repository | Configured ID-to-URL allowlist |
| Filesystem | Fresh per-task workspace; no arbitrary host path |
| Runner | Research requires nspawn; local runner is trusted-only |
| Credentials | Host-side clone; no token in the workspace, container, or logs |
| Egress | Research cannot reach GitHub; write push requires a separate egress policy |

## Alternatives

- Accept an arbitrary repository URL and decide read versus write from the prompt. The agent would be inside the enforcement boundary; rejected.
- Let Pi run `git clone` with a host credential. This exposes credentials to the agent and container; rejected.
- Use one `repository` field with an `access` flag. A flag is easier to confuse with the actual credential path; separate fields keep the two operations distinct.
- Support all public Git hosts initially. Broader host parsing increases SSRF and redirect surface; start with one canonical host and add hosts explicitly.

## Consequences

- Read-only research cannot run on the current local runner because that runner has host authentication. It waits for the nspawn and egress work.
- Write tasks need a token source and push policy before they can produce remote artifacts.
- A malicious public repository can still prompt-inject the model or execute malicious tests inside the sandbox. Read-only means no repository writes or push, not safe code execution.
- The write allowlist selects a checkout; it is not a filesystem sandbox. Local-runner tasks share the service user and workspace root, so they can reach sibling checkouts. Isolation requires the nspawn path.
- The API/MCP contract grows by one field and requires client changes. Field names remain proposals until confirmed.
- Checkout currently runs synchronously inside `POST /v1/tasks` before the task is registered. The MCP adapter therefore uses a longer `start_task` timeout than other calls; a slow checkout still delays the task ID and the task cannot be cancelled until registration. A dedicated checkout slot limits host-side clones to one at a time, independently of runner concurrency. A request that cannot acquire the slot within 30 seconds receives `repository_busy` instead of waiting for the adapter timeout. The adapter start-task timeout defaults to 180 seconds, covering the 30-second slot wait, the 120-second clone timeout, and handoff margin. Checkout registration is conditional on the server accepting requests, remains registered through task insertion and runner handoff, and shutdown tracks and waits for registered checkouts. Async provisioning is an open alternative.
- A checkout can be retained when store insertion or launch fails after a successful clone. This belongs to the workspace retention and cleanup question, not to a claimed guarantee.

## Open questions

1. Is GitHub the only read source initially, or is a host allowlist needed?
2. Are private read-only repositories allowed? If so, which credential path?
3. Is task execution of repository tests part of read-only research?
4. Which write repositories are in the initial allowlist?
5. Where does the host-side clone credential come from, and how is it rotated?
6. Is push enabled at all in the first implementation?
7. What are the workspace retention and cleanup rules?

## References

- `docs/adr/0002-http-mcp-contract.md`
- `docs/adr/0004-github-token-and-resource-defaults.md`
- `docs/adr/0008-egress-isolation.md`
- `docs/implementation-plan.md`

## Acceptance scope (ADR-0027)

Accepted as the repository access boundary. The self-hosted runner group restriction remains a mandatory public-release gate and is not verified here.
