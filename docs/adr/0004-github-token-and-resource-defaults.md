# ADR-0004: GitHub token and resource defaults

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-11-30
- Source: Implementation brief sections 3.2 (pre-holiday item 4), 5.2, 5.4, 8.2, and 9
- Deciders: User (on acceptance)

> The GitHub fine-grained token scope and the concrete values for `max_concurrency`, `cpu`, `memory`, and `timeout` are undecided. This ADR proposes placeholders and a calculation method so implementation can proceed. The values are not decisions.
>
> Implementation status (current): GitHub access is implemented through the GitHub App + external credential gateway path (ADR-0033/ADR-0034); the fine-grained-token/T1-T3 path above is not active in home-agents. Per-Task `resources.cpu` and `resources.memory_mib` overrides are rejected. The NixOS service still exposes `services.home-agents.cpu` and `.memory` as service-level options for the nspawn backend (ignored by the local runner); the runner clamps the effective timeout to 1-86400 seconds.

## Context

- The egress proxy injects the GitHub token and LLM API key (phase d). Secrets never enter the container.
- The recommendation is a fine-grained GitHub token limited to specific repositories, pushing branches only, with humans performing merges.
- `max_concurrency`, `cpu`, `memory`, and `timeout` become NixOS module options, but the server hardware is unknown, so the values are unset.
- The default model is `opencode-go/deepseek-v4.1-flash` (settled). Each task can override it.

## Confirmed constraints

- Secrets never enter the container and are never passed to it through environment variables.
- The GitHub token is fine-grained and scoped to specific repositories (recommendation).
- Agents push branches; humans merge (recommendation).
- The default model is `opencode-go/deepseek-v4.1-flash`.
- `max_concurrency`, `cpu`, `memory`, `timeout`, and `model` must be configurable as options.
- Concrete values are unset. Initial values are placeholders with reasons recorded in this ADR.

## Proposal

Everything below is a proposal, not a decision.

### 1. GitHub fine-grained token

#### Issuance-unit options

| Option | Behavior | Pros | Cons |
| --- | --- | --- | --- |
| T1 (recommended candidate) | One token per repository | Minimal scope. Limited blast radius | More tokens as repositories grow |
| T2 | One token per user across repositories | Easier management | Broader scope. Shared across tasks |
| T3 | One token per task | Least privilege, better auditability | Requires automated issuance and revocation. Operational overhead |

- Start with T1 as the recommended candidate. Consider T3 only when needed.
- The final issuance unit is undecided. Wait for the user.

#### Permissions (draft)

| Permission | Level | Reason |
| --- | --- | --- |
| `Contents` | Read and write | Push branches and read code |
| `Metadata` | Read | Required for fine-grained tokens |
| `Pull requests` | Read (default); Write only if the agent must open PRs | Read does not prevent merges; merging is possible with `Contents: write`. Write also allows opening pull requests |
| `Workflows` | No access | Do not let the agent change CI definitions |
| `Administration` | No access | Do not allow settings changes |
| `Secrets` | No access | Do not expose repository secrets |

- Proposal: do not push to the default branch. Agent work happens on branches.
- `Contents: write` is repository-wide, not branch-scoped. The token alone does not prevent updates to the default branch.
- A repository ruleset or branch protection on the default branch can block direct pushes. Confirm that the token's principal is not in the bypass list.
- Required approvals control when a pull request may merge, not who may merge it. A merge-capable principal can merge an already approved pull request without bypassing the ruleset.

| Merge policy | Agent may merge | Required merge control |
| --- | --- | --- |
| humans merge | No | A qualifying control that denies all merge paths and direct updates to the protected branches in scope (see below) |
| humans approve | Yes, after approval | The protected branch requires a pull request with human approval, and the agent cannot bypass that requirement. Once approved, the agent may merge |

- Scope of "humans merge": the default branch and any other protected branch named by the policy. Merges into unprotected branches are outside the guarantee unless the policy says otherwise.
- `Pull requests: Read` alone is not a merge control: merging may be possible with `Contents: write`.
- A default-branch ruleset or protection qualifies only if it denies direct updates and merges by the agent principal on every protected branch in scope, and the principal cannot bypass it.
- A proxy/API block qualifies only if it denies every merge path available to the task (REST, GraphQL, auto-merge, merge queue) and direct updates to those branches, or those paths are independently restricted. Rejecting only a REST merge of an approved pull request is not sufficient evidence.
- Verify the chosen control with an already approved pull request, and also attempt the other paths available in the environment (GraphQL, auto-merge, merge queue, direct branch update) as applicable.
- Pull-request creation is independent of the merge policy. Grant `Pull requests: Write` only if the agent must open or update pull requests; otherwise keep Read. This permission does not change the merge policy.
- No `Administration` permission means the agent cannot change the ruleset. A human configures it outside the agent's token scope.
- Proposal: expiry around 90 days. Document the renewal procedure. Not confirmed.
- Store the token in the egress proxy's secret store. It must not appear in the Nix store, repository, container, logs, or HTTP responses.
- Until the proxy exists in phases (a) through (c), either avoid GitHub pushes or use a temporary host-authenticated path. Document the temporary path in the README/ADR and do not leave an implementation that breaks the proxy-injection boundary.

#### LLM API key

- The egress proxy injects it in the real design (phase d).
- Phase (a) host-auth exception: the local runner launches Pi on the host as the same OS user. Pi and any tools it launches can read the host Pi auth and configuration store; OS permissions do not isolate them. Phase (a) therefore trusts the local Pi and the code and tools it runs. Use phase (a) only with trusted repositories. Untrusted code requires the container path (phase b/d) with the egress proxy. The API and runner must not read, forward, log, or copy credentials; do not pass API-key environment variables to the child, copy auth files into task working directories, or mount them into containers. Passing the `AGENT_GH_OP_REF` item reference is not credential forwarding: it contains no secret and only tells the host Pi wrapper which 1Password item to resolve. Loopback limits who can reach the API, not what Pi can read. Remove the exception before public exposure in phase (c).
- Never put the key in HTTP requests, MCP tool arguments, logs, or task metadata.

### 2. Resource defaults (placeholders)

#### Server inventory

Concrete values cannot be settled until these facts are known. Ask the user to provide:

```sh
nproc
free -h
df -h /
systemd-detect-virt
```

- CPU cores, memory, free disk, and virtualization.
- Load from existing home-lab services.
- Whether to build NixOS on the server or use a remote builder.

#### Placeholder values

These assume roughly 8 vCPU and 16 GiB. **They are placeholders, not decisions.**

| Option | Placeholder | Reason | Note |
| --- | --- | --- | --- |
| `max_concurrency` | `2` | At 4 GiB per task, 8 GiB is used, leaving room for the host and builds | Count limit. Use the 8-GiB fallback below if needed |
| `cpu` | `2` | Two tasks at two cores each leaves room for builds and `nixosTest` | Suggested default, not a hard limit |
| `memory` | `4096` (MiB) | Headroom for Pi, Node.js, and test runs | Suggested default. Tune after measurement |
| `timeout` | `1800` (seconds) | 30 minutes allows long builds and tests while stopping runaway tasks | Allow per-task override |
| `model` | `opencode-go/deepseek-v4.1-flash` | Settled by the brief | Allow per-task override |

- Proposed formula: `sum(cpu of concurrent attempts) + reserve <= physical cores`, and `sum(memory of concurrent attempts) + host reserve <= physical memory`.
- These are suggested defaults, not hard limits. Admission control must evaluate each attempt's requested values; when overrides differ, use the sum of concurrent allocations, not `max_concurrency` times a single default.
- If the server has less than 16 GiB, the proposed fallback is `max_concurrency = 1`, `cpu = 1`, `memory = 2048` MiB, `timeout = 1800` s.
- Whether to clamp per-task values is undecided. If not clamped, queue or reject a request whose allocation would exceed the budget.
- After measurement, supersede this ADR with a new one rather than editing the table in place.
- Proposal: use the brief's option names `max_concurrency`, `cpu`, `memory`, `timeout`, and `model`, even though NixOS convention is camelCase. Not confirmed.

#### Override precedence (draft)

1. Per-task values (`resources` / `model` in `start_task`)
2. NixOS module options
3. Built-in defaults

- If the `max_concurrency` count is exceeded, the task waits in the queue.

### 3. Cost limits

- Raised as a topic but no amount is set. This ADR does not decide it.
- Discuss it together with cloud service selection (Cloud Logging, GCS, Firestore) and retention periods.

## Alternatives

- Use a GitHub App and short-lived installation tokens. More granular than fine-grained tokens, but requires app operation and token issuance. The brief recommends fine-grained tokens, so this is out of the initial proposal.
- Keep resource limits only in container launch arguments rather than NixOS module options. This weakens configuration consistency; the module options should be authoritative.
- Make `max_concurrency` unlimited and never queue. This risks overloading the host; do not adopt.

## Consequences

- Tighter token permissions limit what the agent can do (open PRs, rerun CI, and so on). When something is missing, confirm the need before widening permissions.
- Placeholder resource values may cause OOM or latency. Observe in M2's `nixosTest` and phase (c) on the real server, then tune.
- A 90-day expiry requires renewal. Missing it will fail tasks, so add monitoring or a procedure.

## Open questions

1. Which issuance unit: T1, T2, or T3?
2. Must the agent open or update pull requests? If yes, grant `Pull requests: Write`; this is independent of the merge policy.
3. Which merge policy is used: "humans merge" or "humans approve"? For "humans merge", which protected branches are in scope, and which control denies all merge paths and direct updates on them? How is it verified with an approved pull request and the other available paths?
4. What is the token expiry and renewal procedure?
5. What are the server's actual CPU, memory, and disk values?
6. Are the placeholders `2` / `2` / `4096` / `1800` acceptable? When will they be measured and tuned?
7. Should NixOS options use `max_concurrency` (snake_case) or `maxConcurrency` (camelCase)?
8. Should per-task resource requests be clamped?
9. Where is the cost limit managed, and may work proceed without one?

## References

- Implementation brief sections 3.2, 5.2, 5.4, 8.2, and 9
- ADR-0002 (`resources` fields), ADR-0003 (build)
- `docs/implementation-plan.md`, M2, M4, and M5

## Addendum: unsupported resource overrides

The runner enforces concurrency and the task timeout. It does not enforce CPU or
memory limits, so requests carrying `cpu` or `memory_mib` are rejected before a
task is inserted or launched instead of being accepted and ignored. A future
runner that can enforce those limits must add them with an explicit policy and
tests; this addendum does not choose production CPU or memory values.

## Acceptance scope (ADR-0027)

Accepted as the least-privilege token and resource boundary. This does not verify deployed permissions, and unsupported CPU/memory overrides are rejected rather than treated as enforced.
