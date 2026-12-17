# home-agents implementation plan

> Historical planning document. The repository has since been renamed to
> `home-agents` and substantial implementation has landed; current behavior and
> ADR statuses are documented in `README.md`, `docs/adr/README.md`, and the
> operational guides. Milestone and layout sketches below are retained as the
> original plan and are not the current implementation contract.

- Status: Archived planning draft
- Date: 2026-11-30
- Brief: [`../home-agents-implementation-prompt.md`](../home-agents-implementation-prompt.md)
- Purpose: Turn the staged plan in brief section 3.2 into work units, validation methods, and decision gates. Do not add requirements that are not in the brief. Mark undecided items as proposals and do not treat them as decisions.

---

## 1. Premises

### 1.1 Settled by the brief

- The outer agent and voice interface stay as they are. This repository does not implement them.
- Build one canonical HTTP API. MCP and the web UI are its clients.
- `start_task` returns immediately; `get_status` polling reports completion.
- Start an isolated environment per task. The default is a NixOS Container (nspawn). Do not include microvm.nix in the initial implementation.
- The inner agent is plain Pi Coding Agent initially.
- The default LLM is `opencode-go/deepseek-v4.1-flash`; each task may override it.
- Never put secrets in the container. The egress proxy injects credentials (real implementation in phase d).
- Containers are disposable. Persist conversations, logs, and artifacts outside.
- The repository is a Nix flake. The NixOS module must build for both aarch64 and x86_64.
- Do not settle undecided items unilaterally. Record temporary choices in ADRs as proposals.

### 1.2 Assumptions

- The Nix flake devShell provides GHC, cabal, Node.js 22, and TLA+.
- Phase (a) runs on the local Mac. Real Pi, NixOS, and public-ingress validation happens in the user's environment.
- Automated tests replace unavailable external services with fakes.
- The implementation agent cannot commit; the user commits and opens pull requests.

### 1.3 Working principles

1. Use the acceptance criteria in brief section 9 as completion conditions. Do not add inferred conditions.
2. One PR, one concern. Do not mix phases in a PR.
3. When an undecided item blocks implementation, write a proposal in an ADR and implement while it is `Proposed`. Accept breaking changes after confirmation.
4. Distinguish "temporary to make it run" from "settled specification" in code, docs, and commits.
5. Build tests so external dependencies (Pi, nspawn, public ingress) can be replaced with fakes.
6. Each PR report states which checks ran, which checks were environment-blocked, and what is deferred.

---

## 2. Overall order

```text
M0 Pre-holiday (design drafts)
  ├─ ADR-0001 state machine (proposal)
  ├─ ADR-0002 HTTP / MCP contract (proposal)
  ├─ ADR-0003 build toolchain (proposal)
  ├─ ADR-0004 GitHub token / resource defaults (proposal)
  ├─ public ingress contract
  └─ README / flake / ADR process
        │
        ▼
M1 Phase (a): shortest path on the Mac
  ├─ Types, state machine, store (pure logic)
  ├─ Local Pi runner (replaceable)
  ├─ Servant HTTP API
  ├─ TypeScript MCP adapter
  └─ Automated tests plus a manual smoke procedure
        │
        ▼
M2 Phase (b): NixOS module + nspawn + nixosTest
        │
        ▼
M3 Phase (c): server deployment + public ingress + personal AI agent (end of the first half)
        │
        ├─→ M4 Phase (d) egress proxy
        ├─→ M5 Phase (e) state transitions, persistence, off-host logs
        ├─→ M6 Phase (f) Elm web UI
        └─→ M7 Phase (g) pi-optchat evaluation
```

M3 is the shortest usable milestone. M4 and later follow M3, but the (d) design research may run alongside (b). M6 and M7 are the first candidates to cut if time is short (brief section 3.2).

---

## 3. Milestones

### M0 Pre-holiday — design drafts

**Goal**: Surface options, recommendations, and consequences for undecided items so implementation does not stall waiting for decisions. Do not decide.

**Deliverables**

| Deliverable | Content |
| --- | --- |
| `docs/adr/0001-task-state-machine.md` | State types, transitions, host-restart options, parallel tasks and pi-optchat profile options |
| `docs/adr/0002-http-mcp-contract.md` | HTTP endpoints, MCP tools, inputs and outputs, errors, client attribution |
| `docs/adr/0003-build-toolchain.md` | `haskell.nix` versus nixpkgs `haskellPackages`, flake outputs, caching |
| `docs/adr/0004-github-token-and-resource-defaults.md` | Fine-grained token scope, placeholders and calculation for `max_concurrency` / `cpu` / `memory` / `timeout` |
| `docs/deploy.md` | Application deployment contract and a public personal-agent example |
| `README.md` / `flake.nix` / `docs/adr/README.md` | Repository entry point and ADR process |

**Acceptance criteria mapping (brief section 9, pre-holiday)**

- The state-machine draft is proposed in an ADR and explicitly marked unconfirmed.
- The MCP / HTTP tool schema draft is documented and usable as the starting point for Servant types. It is explicitly marked unconfirmed.
- The application/ingress boundary and a public personal-agent example are recorded. Ingress implementation is the user's infrastructure responsibility.
- The GitHub fine-grained token scope and initial resource values are proposed, not treated as decisions.

**Completion condition**: The user reviews the direction of ADR-0001 and ADR-0002 (especially state names and API shape) and decides whether M1 may proceed. Even without approval, M1's validation scope may proceed with `Proposed` contracts (principle 3 in 1.3).

---

### M1 Phase (a) — shortest path on the Mac

**Goal**: Without containers, run "MCP → HTTP API → Pi launch → result via `get_status`". Make the isolation environment replaceable.

**First step**: model-check ADR-0001's state machine before runner work. `specs/TaskStateMachine.tla` covers attempts, cancellation, resume, and restart reconciliation; TLC checks state and transition invariants plus cancellation liveness. This validates the design, not Haskell conformance; `scripts/check-tla-traces.sh` replays TLC action edges through the Haskell store.

**Sub-milestones**

#### M1-0 Spike: confirm Pi's execution contract

- Establish what exit, cancellation, and timeout mean when one task launches one Pi child process in the target version.
- Record the difference between `--mode json` terminal events and exit codes, and `--mode rpc` `agent_settled` / `agent_end`. `agent_settled` does not prove success; success detection combines exit code and final message.
- Check session persistence (`--session-dir` / `--session-id`) and whether it supports phase (e) resume.
- Record the results in `docs/adr/0005-pi-invocation.md` (Proposed). Do not settle the invocation method.

**Completion condition**: For the candidate invocation method, the observation method for normal exit, abnormal exit, cancellation, and timeout is known.

#### M1-1 Types, state machine, store

- Create the Haskell package `home-agents-api` under `backend/`.
- `HomeAgents.Types`: `TaskId`, `TaskState`, `TaskSpec`, `TaskStatus`, `LogEntry`, `ClientLabel`, `TaskError`.
- `HomeAgents.StateMachine`: a pure transition function using ADR-0001's `Proposed` states.
- `HomeAgents.Store`: task registration, state updates, log append. Phase (a) uses memory plus a JSONL file per `task_id`. SQLite is phase (e).
- Store the requesting client as a self-declared label, not an authenticated identity.
- Log sequence numbers are reconstructed from JSONL when logs are loaded; an incomplete final JSONL line is ignored and truncated before appending.
- Unit tests: all transitions, terminal immutability, unknown stored state values, log append order.
- Model checking: `specs/TaskStateMachine.tla` and `scripts/check-tla.sh`.

**Completion condition**: Pure-logic tests pass with `cabal test`, and the TLA+ model passes TLC.

#### M1-2 Local Pi runner

- Make `HomeAgents.Runner` an interface with minimal operations: `launch`, `cancel`, `wait`, `cleanup`.
- `HomeAgents.Runner.LocalProcess`: launch Pi asynchronously in a working directory.
  - Read JSONL from stdout and write normalized logs and state updates to the store.
  - Reap the child and record its exit code. Do not leave zombies.
  - Cancel by stopping the process group, then force-killing after a grace period.
  - Handle timeouts in the runner, independent of when MCP exposes cancellation.
  - Enforce the concurrency limit; excess tasks remain `queued`.
- Working-directory creation and repository preparation belong outside the runner.
- Provide fake Pi executables for tests: normal exit, delay, abnormal exit, hang, and heavy output.
- Document the trusted local-only host-auth exception in the README and ADR. The local Pi and the tools it launches run as the host user and are not isolated; use this path only for trusted repositories. Bind the API to loopback by default. Never pass secrets through HTTP, MCP, or logs.

**Completion condition**: Automated tests with a fake Pi cover "accepted → delayed completion", "accepted then abnormal exit", "cancel", and "no child remains after timeout".

#### M1-3 Servant HTTP API

- Define the Servant type in `HomeAgents.API`, starting from ADR-0002's `Proposed` contract.
- Phase (a) endpoints:
  - `POST /v1/tasks` (`start_task`) — return `task_id` immediately after acceptance.
  - `GET /v1/tasks/{task_id}` (`get_status`) — state, step, recent logs, changed files.
- May be implemented but not exposed over MCP (unconfirmed in ADR-0002):
  - `POST /v1/tasks/{task_id}/cancel`
  - `GET /v1/tasks/{task_id}/logs`
- Use ADR-0002's draft error representation. Unknown tasks return 404.
- Provide `GET /healthz` for liveness. This is an operational minimum, not a new requirement.
- Start Warp from `app/Main.hs`. Configure through environment variables or CLI arguments. Default to `127.0.0.1`.

**Completion condition**: An HTTP integration test with a fake runner shows `start_task` returning immediately and `get_status` reporting state.

#### M1-4 TypeScript MCP adapter

- Create a thin Node.js 22 + TypeScript layer under `mcp-adapter/`.
- Implement an MCP Streamable HTTP server. Expose only `start_task` and `get_status` in phase (a), matching the acceptance criteria. Do not list `cancel_task` or `get_logs` until ADR-0002 is confirmed, even if the API supports them.
- Configure the HTTP API URL, client label, and timeouts. Never put secrets in tool arguments.
- Return MCP tool errors without leaking HTTP internals.
- Tests: unit tests against a fake HTTP API, plus, where possible, an end-to-end test with the built Haskell API and a fake Pi.
- Manual procedure: call `start_task` then `get_status` from MCP Inspector. A public personal AI agent comes in phase (c).

**Completion conditions (brief section 9 (a))**

- The Haskell HTTP API runs as an ordinary process on the Mac.
- The thin TypeScript MCP adapter calls that HTTP API.
- Pi can be launched in a local directory without containers. The container layer is replaceable.
- MCP Inspector (or equivalent) can call `start_task` on the Mac.
- Local Pi runs and `get_status` returns the result.

**Environment constraint**: Real Pi launch and MCP Inspector operation happen in the user's environment. The agent delivers automated tests with fake Pi / fake API and the written procedure.

---

### M2 Phase (b) — NixOS module and nspawn

**Goal**: On a Mac-hosted VM, automatically test NixOS module and nspawn container creation and destruction. Provide the insertion point for the egress proxy.

**Work**

1. **Spike: compare container launch methods** (ADR-0006, Proposed)
   - `nixos-container create --flake` on demand.
   - A predefined template launched with `systemd-nspawn`.
   - Compare startup time, flake evaluation cost, networking, and testability.
   - Do not decide unilaterally. M2 implements one temporarily behind a `ContainerBackend` interface while the comparison is pending.
2. **NixOS module** (`nix/module.nix`)
   - Options, using the brief's names: `max_concurrency`, `cpu`, `memory`, `timeout`, `model`.
   - Additional operational options: `enable`, `api.address`, `api.port`, `runner` (`local` / `nspawn`), and similar. Record additional options as implementation details in an ADR, not requirements.
   - Default `model = "opencode-go/deepseek-v4.1-flash"`.
   - Use ADR-0004's placeholders for numeric values and document in the module description and README that they are not settled.
3. **nspawn runner**
   - Bind-mount the working repository into the container.
   - Design toward `privateNetwork`. Propose the interface, NAT, and proxy path in an ADR; do not settle them.
   - Never pass secrets to the container. With no proxy in phase (b), state clearly that outbound LLM access is unavailable when egress is restricted, or document a temporary test path in an ADR.
   - Implement container create, start, stop, destroy, and log collection behind the interface.
4. **nixosTest** (`nix/tests/container.nix`)
   - Boot a VM, create a container, verify startup, stop it, and destroy it automatically.
   - If possible, complete one task with a fake Pi.
   - Provide insertion points for egress-proxy and outbound-restriction tests. The real implementation is phase (d).
5. **Both architectures**
   - Do not hard-code `system` dependencies in the module.
   - Add the VM test to the flake `checks`. Confirm x86_64 on the real server in phase (c).

**Completion conditions (brief section 9 (b))**

- The NixOS module exposes `max_concurrency`, `cpu`, `memory`, `timeout`, and `model`.
- `nixosTest` (or an equivalent VM test) automatically creates and destroys a container.
- The module is written so it builds for both aarch64 and x86_64.

---

### M3 Phase (c) — server and public personal AI agent (end of the first half)

**Goal**: Deploy the application to a server, expose MCP through an infrastructure-owned authenticated ingress, connect a public personal AI agent, and submit a task with a result returned.

**Work**

1. Deploy the flake to the NixOS server. Record the application deployment contract in `docs/deploy.md`.
2. Use the nspawn runner with a controlled fake Pi for the public M3 check. Do not place the local host-auth runner behind public ingress; real model execution requires the M4 egress control.
3. Configure the infrastructure-owned ingress and its authentication for the MCP hostname. The application does not select the ingress implementation or identity provider.
4. Prepare the Web UI entry only on a private/LAN client path. The UI itself is M6; do not expose the raw HTTP API through public ingress.
5. Test a public personal AI agent's MCP authentication. Record the result in `docs/adr/0007-remote-mcp-authentication.md` (Proposed).
6. From the agent, invoke `start_task` once, then poll `get_status` until it reaches `succeeded` and returns the expected fake-Pi result. A terminal failure is not a pass.

**Completion conditions (brief section 9 (c))**

- The flake can deploy to the server.
- The service is exposed through an infrastructure-owned authenticated ingress.
- A direct public connection to either service port fails.
- A public personal AI agent can authenticate and connect over MCP.
- A controlled fake-Pi task succeeds through the public MCP path. This validates transport, ingress, and task lifecycle, not real-model execution.

**Failure handling**: If OAuth fails, report the cause and the next options, including a Bearer token. Do not make a fallback the production configuration unilaterally. If necessary, cut M6 / M7 to protect M3.

**Environment constraint**: Real server, ingress, and public-agent operations happen with the user. The agent provides configuration, procedures, and verification items.

---

### M4 Phase (d) — egress proxy

**Goal**: Keep upstream credentials out of containers, require network-level egress control, and prove that a bypass fails.

**Work**

1. **ADR-0008 (Proposed)**: record the application's egress requirements. The proxy product, TLS interception, network namespace, and credential store are infrastructure-owned; do not select them in this repository.
2. Define the configurable allowlist contract. The initial destinations are the LLM API and GitHub; concrete hosts, ports, and paths are infrastructure values.
3. Ensure the application never places the LLM API key or GitHub token in container environment variables or files. The infrastructure egress control supplies authentication.
4. Tests: an allowed destination succeeds through the egress path, a connection that actually bypasses it fails, an unpermitted host is rejected, no upstream credential exists in the container, and credential scope is enforced per host/path. Verify the network behavior with `nixosTest`.

**Completion conditions (brief section 9 (d))**

- No upstream credential exists in the container.
- Only permitted destinations (initially the LLM API and GitHub) are reachable.
- The egress control supplies authentication and cannot be bypassed.
- A real-model task succeeds through the infrastructure egress path without credentials in the container.

---

### M5 Phase (e) — state transitions and persistence

**Goal**: Reference and resume sessions after container destruction, and investigate logs even if the host fails.

**Work**

1. Implement ADR-0001's restart policy after user confirmation. If unconfirmed, document the temporary behavior in an ADR and do not call it a decision.
2. Metadata storage: compare SQLite and Firestore (ADR-0009, Proposed). Replace the phase (a) in-memory implementation.
3. Log storage: keep per-`task_id` JSONL and forward to Cloud Logging or GCS. Retention is undecided; make it configurable and propose initial values.
4. Artifacts: push the work branch (GitHub token scope in ADR-0004). Working-directory snapshots are optional.
5. Add `list_sessions` / `get_session` to the HTTP API and MCP. Follow the confirmed relationship between session ID and `task_id` in ADR-0002.
6. Resume: start a new container with the same `task_id` and load the branch and conversation history. Use Pi's session format from M1-0.
7. Tests: `list_sessions` / `get_session` after destruction, off-host log delivery, and restart behavior.

**Completion conditions (brief section 9 (e))**

- `list_sessions` / `get_session` return contents after the container is destroyed.
- Logs are traceable off-host (Cloud Logging or GCS).
- Restart behavior matches the pre-holiday draft after user confirmation. If unconfirmed, the temporary behavior is documented in an ADR.

---

### M6 Phase (f) — first web UI

**Goal**: Put an Elm client of the same HTTP API on a private/LAN path, or behind a separately defined restricted API route.

**Work**

1. Generate Elm types and decoders from the API type with `servant-elm`. Avoid duplicate definitions.
2. Screen 1: task list and creation (repository, prompt, model, resources).
3. Screen 2: task detail (state, step, logs, changed files, cancel, additional instructions).
   - ADR-0028 defines a terminal-task follow-up through `POST /v1/tasks/{task_id}/messages`. The web UI must not claim to steer a running attempt.
   - Log updates use SSE as a proposal. If another mechanism is chosen, record the reason in an ADR.
4. Screen 3: session history and resume.
5. Serve on a private/LAN path, or define a restricted API route before placing the UI behind public ingress. Do not expose the raw HTTP API through ingress.

**Completion conditions (brief section 9 (f))**

- A task can be created on the private/LAN path, or through an explicitly defined restricted API route, with repository, prompt, model, and resources.
- The detail screen shows state, step, logs, and changed files, and can cancel.
- Additional instructions: either a working submission (requires a confirmed API) or an explicitly disabled/unavailable control with the reason. Do not claim it works without the API.
- Session history can be opened and resumed.
- If log updates do not use SSE, the detail screen still meets its requirements and the reason is in an ADR.

---

### M7 Phase (g) — pi-optchat evaluation

**Goal**: Verify on real hardware whether sessions survive and resume in disposable environments, and gather evidence for adoption. Do not declare adoption.

**Work**

1. Point `OPTCHAT_HOME` at persistent storage in the test environment and verify sessions survive container destruction.
2. Check the feasibility of a `Store` replacement using an edge-managed storage service.
3. Verify that the summary model can be changed to `opencode-go/deepseek-v4.1-flash`.
4. Compare profile-versus-parallel-task options with ADR-0001.
5. Record results in `docs/adr/0010-pi-optchat-evaluation.md`. Keep adoption or rejection as a proposal.

**Completion conditions (brief section 9 (g))**

- Sessions survive and resume in disposable environments (real or equivalent).
- Evidence for the summary model and profile-splitting policy is documented.
- Adoption remains a proposal, not a declaration.

---

## 4. Repository layout (planned)

```text
home-agents/
├── flake.nix                     # devShell / NixOS module / checks (added per phase)
├── README.md
├── home-agents-implementation-prompt.md
├── docs/
│   ├── implementation-plan.md    # this file
│   ├── deploy.md                 # M3
│   └── adr/
│       ├── README.md
│       ├── 0001-task-state-machine.md
│       ├── 0002-http-mcp-contract.md
│       ├── 0003-build-toolchain.md
│       ├── 0004-github-token-and-resource-defaults.md
│       └── ...                   # 0005 and later per phase
├── backend/                      # Haskell / Servant
│   ├── home-agents-api.cabal
│   ├── app/Main.hs
│   ├── src/HomeAgents/
│   │   ├── Types.hs
│   │   ├── StateMachine.hs
│   │   ├── Store.hs
│   │   ├── Runner.hs
│   │   ├── Runner/LocalProcess.hs
│   │   ├── Runner/Nspawn.hs      # M2
│   │   ├── API.hs
│   │   └── Server.hs
│   └── test/Spec.hs
├── mcp-adapter/                  # TypeScript / MCP Streamable HTTP
│   ├── package.json
│   ├── tsconfig.json
│   └── src/
├── nix/
│   ├── module.nix                # M2
│   └── tests/container.nix       # M2
└── web/                          # Elm (M6)
```

- Directory names are implementation choices, not requirements.
- The split between `backend/` (Haskell) and `mcp-adapter/` (TypeScript) follows brief section 4.

---

## 5. Verification plan

| Check | Target | Method | Where | Phase |
| --- | --- | --- | --- | --- |
| State-machine unit tests | Transitions, terminal states, restart | `cabal test` | Mac / Linux | M1 |
| State-machine model | Cancellation, resume, restart invariants and liveness | TLC via `scripts/check-tla.sh` | Mac | M1 |
| Trace replay | TLC action edges replayed through the Haskell store | `scripts/check-tla-traces.sh` | Mac | M1 |
| TLA+ mutation checks | Direct queued-to-interrupted and terminal-rewrite mutations are rejected | `scripts/check-tla-mutations.sh` | Mac | M1 |
| Flake checks | Haskell test suite, small TLA+, mutation checks | `nix flake check` | Mac / Linux | M1 |
| CI | Haskell tests, small TLA+, trace replay, mutation checks | GitHub Actions | GitHub | M1 |
| Store unit tests | Append, read, ordering | `cabal test` | Mac / Linux | M1 |
| Runner failure cases | Normal, delay, abnormal exit, cancel, timeout, zombies | Fake Pi + `cabal test` | Mac / Linux | M1 |
| HTTP integration | `start_task` / `get_status` / 404 / errors | Fake runner + HTTP client | Mac | M1 |
| MCP unit tests | Tool schema, argument validation, error mapping | `node --test` + fake API | Mac | M1 |
| MCP integration | MCP → real HTTP API → fake Pi | Built API + fake Pi | Mac | M1 |
| Manual smoke | MCP Inspector → real Pi | Written procedure | User's Mac | M1 |
| VM test | Container create/destroy/task run | `nixosTest` | Mac (linux-builder / VM) | M2 |
| Direct bind isolation | Direct nspawn exposes only the task workspace, not a sibling | `nixosTest` | Linux | M2 |
| Both architectures | Module evaluation and build | `nix flake check` / real server | Mac + server | M2 / M3 |
| Real connection | Infrastructure ingress / public-agent OAuth | Manual + logs | Server | M3 |
| Egress isolation | Allow, deny, credential injection, no secrets | `nixosTest` + infrastructure | Mac + server | M4 |
| Persistence | Post-destroy reads, off-host logs, restart | `nixosTest` + manual | Mac + server | M5 |
| Web UI | Three screens, ingress auth, resume | Elm tests + manual | Mac + server | M6 |
| optchat | Persistence, resume, summary model, profiles | Manual + notes | Test environment | M7 |

**Common policy**

- Put external dependencies behind interfaces and test with fakes.
- Do not substitute automated tests for real Pi, real nspawn, or real ingress. Record manual procedures and results.
- If a test cannot run due to environment constraints, state why and where it can run in the PR.

---

## 6. Open decisions and gates

> Historical plan. ADR-0027 records the current security-first scope. Where
> this section conflicts with an ADR status, `docs/adr/README.md` and ADR-0027
> take precedence.


### 6.1 Gates

| Gate | When | Decision | Decider | If undecided |
| --- | --- | --- | --- | --- |
| G0 | Before M1 | Are ADR-0001's state names and ADR-0002's API shape the right direction? | User | Implement with `Proposed` contracts and accept changes after confirmation |
| G1 | Before M2 | Container launch method (`nixos-container create --flake` versus template + `systemd-nspawn`) | User | Record the spike in ADR-0006 and implement temporarily |
| G2 | Before M3 | Public-ingress OAuth compatibility and whether a Bearer fallback is acceptable | Integration result + user | Do not productionize the fallback |
| G3 | Before M4 | Egress-control implementation and HTTPS credential injection | Infrastructure owner | Record requirements in ADR-0008; do not implement the product here |
| G4 | Before M5 | Metadata store (SQLite / Firestore), log store (Cloud Logging / GCS), retention | User | Implement behind a replaceable interface |
| G5 | Before M6 | Whether an additional-instruction API / MCP tool exists | User | ADR-0028 accepts the HTTP follow-up path; MCP exposure remains unconfirmed |
| G6 | Before M7 | pi-optchat adoption | User | Keep evaluation results as a proposal |

### 6.2 Undecided items (from brief section 8.2)

| Item | State | Treatment here |
| --- | --- | --- |
| Task state machine | Undecided | ADR-0001 (Proposed). M1 uses provisional states |
| Completion notification | Under consideration | Polling is settled. Notification remains a later topic |
| pi-optchat adoption and storage | Under consideration | M7 evaluation. ADR-0010 |
| Public-ingress MCP OAuth compatibility | Unconfirmed | M3. ADR-0007 |
| Egress-control implementation | Infrastructure-owned | M4. ADR-0008 requirements |
| GitHub fine-grained token scope | Undecided | ADR-0004 (Proposed) |
| Concrete outbound allowlist | Undefined | M4. Make it configurable and propose initial values |
| `max_concurrency` / `cpu` / `memory` / `timeout` values | Unset | ADR-0004 (placeholders) |
| Container launch method | Undecided | M2 spike. ADR-0006 |
| `privateNetwork` and egress path | Proposal | M2 / M4. ADR-0006 / 0008 |
| HTTP / MCP schemas, errors, client attribution | Draft proposed | ADR-0002 (Proposed). Field names and error model are not confirmed |
| Web UI additional-instruction API | Accepted for terminal tasks | ADR-0028. MCP exposure remains unconfirmed |
| SSE for log streaming | Proposal | M6. Alternatives allowed with an ADR reason |
| Metadata store | Undecided | M5. ADR-0009 |
| Log store, retention, snapshot conditions | Undecided | M5. ADR-0009 |
| Plain Pi versus a custom harness | Under consideration | Plain Pi initially. Deferred beyond M7 |
| Cost limit | Unset | Deferred. Discuss when selecting cloud services |
| microvm.nix as a default option | Undecided | Out of initial scope |
| TypeScript MCP adapter versus native Haskell MCP | Proposal | TypeScript in M1. Record the comparison in ADR-0002 |
| `haskell.nix` versus nixpkgs `haskellPackages` | Under consideration | ADR-0003 (Proposed) |
| Other MCP clients (Gemini, ChatGPT, Claude, Muse) | Unconfirmed | Out of initial scope |
| Repository name `home-agents` | Decided | Renamed from `home-agents` |

---

## 7. Risks

| Risk | Impact | Signal | Response |
| --- | --- | --- | --- |
| Pi's JSON / RPC exit and cancellation semantics differ from assumptions | The runner reports the wrong state | M1-0 cannot observe a terminal event | Choose another mode. Detect success from exit code plus final message |
| The first Haskell build is slow | Slower phase (a) development | `nix develop` takes a long time | Set up a cache such as Cachix (recommended). Keep dependencies small |
| nspawn networking and proxy configuration are difficult | Phases (b) and (d) slip | VM tests cannot control outbound traffic | Automate with `nixosTest` first. Only add the proxy insertion point in M2 |
| Public-ingress MCP OAuth does not work | Phase (c) acceptance fails | The agent cannot complete authentication | Record the cause and report options including Bearer. Do not productionize unilaterally |
| Restart behavior remains undecided | Phase (e) completion is ambiguous | G0 remains unconfirmed | Document temporary behavior in an ADR and do not call it a decision |
| HTTPS credential injection requires TLS termination | Phase (d) design grows | The proxy cannot modify encrypted requests | Compare MITM and a dedicated path in M4. G3 |
| x86_64 server versus aarch64 Mac | More build/test split work | VM tests pass on the Mac but fail on the server | Evaluate the flake on both architectures. Put real-hardware checks in M3 |
| Real Pi / real ingress cannot be verified here | Some acceptance criteria remain unverified | PR validation is empty | Cover with fake-based automated tests and user procedures. State what was not run |
| Agents cannot commit | PR-sized history cannot be created | Changes accumulate in the working tree | Ask the user to commit and open PRs. Keep changes small |

---

## 8. PR split

| PR | Content | Phase | Main validation |
| --- | --- | --- | --- |
| PR 0 | README, flake, implementation plan, ADR-0001 to 0004, ingress contract | Pre-holiday | Document review, `nix flake show` |
| PR 1 | TLA+ state-machine model, trace replay, mutation checks, types, state machine, store, unit tests | (a) | `cabal test`, `scripts/check-tla.sh`, `scripts/check-tla-traces.sh`, `scripts/check-tla-mutations.sh`, `nix flake check` |
| PR 2 | Local Pi runner and fake-Pi tests | (a) | `cabal test` (including failures) |
| PR 3 | Servant API, handlers, HTTP integration tests | (a) | `cabal test` |
| PR 4 | TypeScript MCP adapter, tests, smoke procedure | (a) | `node --test`, MCP Inspector procedure |
| PR 5 | NixOS module and `nixosTest` (container create/destroy) | (b) | `nixosTest` |
| PR 6 | nspawn runner and module wiring | (b) | `nixosTest`, both architectures |
| PR 7 | Deployment contract, ingress integration notes, OAuth notes | (c) | Real connection (user) |
| PR 8 | Egress proxy, allowlist, credential injection | (d) | `nixosTest` |
| PR 9 | Persistence, `list_sessions` / `get_session`, resume | (e) | `nixosTest` + manual |
| PR 10 | Elm web UI, three screens | (f) | Elm tests + manual |
| PR 11 | pi-optchat evaluation and notes | (g) | Manual + ADR |

- PR 1 through 4 split phase (a) into four parts. This does not violate "do not put multiple phases in one PR".
- When adding an ADR during implementation, manage numbering in `docs/adr/README.md`.
- Each PR completion report follows brief section 10: acceptance-criteria results, remaining open questions, and handoff to the next phase.

---

## 9. Immediate work (PR 0)

1. Create `docs/adr/README.md` with the ADR status rules and the "do not mix proposals and decisions" rule.
2. Write ADR-0001 through 0004 as `Proposed`.
3. Write the application deployment contract and public-agent example.
4. Add the README and flake.
5. Ask the user to confirm:
   - ADR-0001's state names and transition direction (G0)
   - ADR-0002's API shape (G0)
   - Server specifications for calculating `max_concurrency` / `cpu` / `memory` / `timeout`
   - GitHub token issuance unit and permissions
   - Ingress implementation, identity provider, and MCP hostname
6. After confirmation, proceed to M1-0 (Pi invocation spike) and M1-1 (types and state machine).

**Not in this PR**: Haskell or TypeScript implementation, the NixOS module, and real ingress configuration. Those start in M1.
