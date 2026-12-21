# Development and testing

Contributor-facing setup, test, and CI details. The top-level [README](../README.md) links to user-facing setup guides; deployment is in [deploy.md](./deploy.md).

## Development environments

- **Mac only** — run the Haskell HTTP API and the TypeScript MCP adapter as ordinary processes. The isolation layer is replaceable; initially Pi runs directly in a local directory.
- **NixOS VM** — use `linux-builder` or an aarch64 NixOS VM. Verify the NixOS module and nspawn container create/destroy cycle with `nixosTest`.
- **Server** — put an authenticated ingress in front of MCP through infrastructure, and connect a public personal AI agent.

## Architecture differences (aarch64 / x86_64)

The client is macOS (aarch64); the server is NixOS and may be x86_64. The flake targets `aarch64-darwin`, `aarch64-linux`, and `x86_64-linux`. The NixOS module must not assume an architecture-specific derivation. Linux packages carry the VM and nspawn tests; the Darwin flake check does not build them.

## Development environment

A Nix flake provides the toolchain. Toolchain selection is a proposal in [`ADR-0003`](./adr/0003-build-toolchain.md).

```sh
nix develop
```

This provides `cabal-install`, `ghc`, `nodejs_22`, `sqlite`, `tlaplus`, `git`, `jq`, `curl`, `actionlint`, `nixfmt`, `cabal2nix`, `prefetch-npm-deps`, `elmPackages.elm`, `elmPackages.elm-test`, and related tools. The Haskell core is in `backend/`.

```sh
nix develop
cabal update
cabal test all
```

## CI dependencies

GitHub Actions dependencies are pinned in [`.github/workflows/actions.lock`](../.github/workflows/actions.lock). After adding or changing a `uses:` reference, regenerate it from the repository root:

```sh
gh extension install github/gh-actions-lock
gh actions-lock
```

Do not edit the lockfile by hand. All workflows, including `.github/workflows/linux-validate.yml`, are covered by the lockfile; `gh actions-lock --verify-local` checks coverage offline.

All workflows set top-level `permissions: contents: read`, and every checkout sets `persist-credentials: false`. `cabal.project` pins the Hackage `index-state`, so dependency resolution does not drift when CI runs `cabal update`; raise it deliberately when updating dependencies. The `test` job keeps its Cabal cache under a runner temp path that it clears before restoring. It restores the cache on pull requests but only saves it on non-pull-request runs on `main`, and its restore fallback only reuses caches with the same `flake.lock` hash (and therefore the same Nixpkgs/GHC toolchain). On an exact cache hit whose restored `packages` directory contains the Hackage index, the job skips `cabal update` because the cache key covers both `cabal.project` (including `index-state`) and `flake.lock`; a fallback or missing cache still runs `cabal update`. The `mcp` job runs the TypeScript tests, and a separate `mcp-package` job runs `nix build .#mcp-adapter`, so `npmDepsHash` drift fails pull-request CI without making the `test` job depend on it. The VM test still enables the MCP service and therefore depends on a valid MCP adapter package when the label-gated `nixos-test` job runs. The `test` job also runs `actionlint` and `nixfmt --check`. Enable the repository's `Require lockfile` workflow execution policy to reject workflows that are not onboarded to the lockfile.

## Local runner

`HomeAgents.Runner` starts one process per task, streams JSONL stdout and stderr into the store, records exit codes, enforces the timeout and concurrency limit, and kills the process group on cancel. The local runner uses host Pi authentication and is limited to trusted local repositories. Local-runner Pi and task processes share the API UID, so all same-UID processes are inside one trust boundary and can read or modify the API home, authentication, database, logs, and workspaces. A repository allowlist selects a checkout in legacy mode; with the configured GitHub credential gateway, canonical GitHub URLs are resolved/checked out through that path. Neither local-runner path is a filesystem sandbox. JSONL logs and per-task Pi session data are written under the configured log root (default `var/home-agents`); the invocation proposal is in [`ADR-0005`](./adr/0005-pi-invocation.md). Success detection currently uses exit code 0; the final-message check remains unverified.

## Cleanup dry run

Retained artifacts can be inspected with the operator-only command documented in [cleanup.md](./cleanup.md). It is read-only and does not delete anything.

## NixOS module and VM tests

`nix/module.nix` provides the NixOS service definition. It exposes `enable`, `package`, `address`, `port`, `home`, `workspaceRoot`, `logRoot`, `databasePath` (default `${home}/state.db`; set it to null for in-memory metadata), `piPath`, `piSettings`, `agentsMd`, `model`, `maxConcurrency` (with legacy `max_concurrency` alias), `cpu`, `memory`, `timeout`, `runner`, `writeRepositories`, `allowedHosts`, `extraPackages`, `agentGhOpRef`, `containerHelper`, and `mcp` options. `piSettings` takes a JSON-compatible attribute set, writes it to `${home}/.pi/agent/settings.json` for the local runner, and passes a writable copy to nspawn tasks through Pi's `PI_CODING_AGENT_DIR`; it is stored in the Nix store and must not contain credentials. `agentsMd` takes a string and installs it as `${home}/.pi/agent/AGENTS.md` for the local runner. For nspawn tasks it is appended to Pi's system prompt via `--append-system-prompt` when `piSettings` is unset, preserving the container's default agent directory; when both are set, the instructions are copied into the writable agent directory alongside `settings.json`. It is also stored in the Nix store. Setting `piSettings` or `agentsMd` back to `null` does not remove an already written local file. With the nspawn runner, `piSettings` and `agentsMd` require `containerHelper.store = "/nix/store"`. The nspawn runner is available when `services.home-agents.containerHelper.enable = true`; it starts each task through the root helper and its systemd socket. Combining `runner = "local"` with `containerHelper.enable = true` is rejected by an assertion because local task processes share the API UID and could reach the helper socket. The MCP adapter service runs under a dynamic user separate from the API user. The backend remains opt-in. The service runs as the dedicated `home-agents` user with `HOME` defaulting to `/var/lib/home-agents`; place Pi authentication there, or set `services.home-agents.home`. The default `piPath = "pi"` requires either an absolute path or a package containing `pi` in `services.home-agents.extraPackages`. Host-user `~/.pi` is not visible because `ProtectHome` is enabled. A `HOME` setting does not carry an interactive 1Password CLI session; provision non-interactive `op` authentication separately for the service user.

The managed container system closure is built from the flake with the fake Pi used by the VM test:

```sh
nix build .#packages.x86_64-linux.container-system
```

This is a NixOS system closure rather than the task rootfs. `container-rootfs` assembles the minimal task rootfs; the Linux `api-nspawn-test`, `api-nspawn-failure-test`, `api-nspawn-resume-test`, and `helper-test` packages exercise container creation, execution, failure reporting, resume across generation replacement, and destruction.

The container system closure and module VM test are built by the self-hosted `nixos-test` CI job:

```sh
nix build .#packages.x86_64-linux.nixos-test
```

All CI jobs use the self-hosted Linux runner. The VM test requires KVM. The Haskell, MCP, and VM jobs therefore run serially on that runner. `mcp` and `test` run for `main` pushes, same-repository pull requests, and manual dispatches on `main`; fork pull requests are skipped. A new pull-request update cancels the previous run for that PR. `nixos-test` runs on pushes to `main`, manual dispatches on `main`, and same-repository pull requests carrying the `linux-test` label. Fork pull requests skip every self-hosted job. The workflow conditions are not access control: a `pull_request` workflow can be changed by the pull request, so the self-hosted runner group must restrict access to trusted workflows and refs. If that restriction cannot be enforced, remove this repository's access to the self-hosted runner before making it public. Run PR validation on GitHub-hosted runners.

## Model checking

`specs/TaskStateMachine.tla` models attempt states, cancellation, resume, and host-restart reconciliation. `specs/RepositoryStartup.tla` models checkout admission, startup registration, runner ownership transfer, and shutdown; its invariants require one cleanup owner, bounded slot accounting, and no surviving startup after shutdown. TLC runs from the devShell.

```sh
scripts/check-tla.sh
scripts/check-tla.sh specs/TaskStateMachine.small.cfg
scripts/check-tla-traces.sh
scripts/check-tla-mutations.sh
scripts/check-container-helper-tla.sh
scripts/check-launch-recovery-tla.sh
scripts/check-launch-recovery-trace.sh
scripts/check-repository-startup-tla.sh
scripts/check-repository-startup-mutations.sh
nix flake check
```

The default configuration uses two tasks and three attempts. The small configuration uses one task and two attempts for quick iteration. The trace replay script dumps the small state graph, converts labeled action edges into JSONL, and replays them through the Haskell store and transition API; unsupported action edges are an error. The mutation script injects a direct queued-to-interrupted transition and a terminal rewrite, and verifies that TLC rejects both. `nix flake check` and CI run the same TLA+ checks: the small TaskStateMachine model, trace replay, ContainerHelper, LaunchRecovery (including the launch decision trace), RepositoryStartup and its mutations, and the TaskStateMachine mutations. `nix flake check` builds the Haskell package with `doCheck = false` on all supported systems, while CI runs the Haskell test suite with `cabal test all`; the module-evaluation check is defined only on Linux, so contributors on macOS must use a Linux host/CI to run it. `.github/workflows/ci.yml` runs the MCP tests and `nix build .#mcp-adapter`, `cabal build/test`, lint/format checks, helper-environment and the same TLA+ checks, web tests, `nix flake check`, and the fake-Pi end-to-end script; its separate `nixos-test` job builds the NixOS/container VM test packages. In the `test` job, Cabal builds all test suites with `--enable-tests --jobs` and runs them with `cabal test all --jobs` (Cabal runs test suites in parallel with `--jobs`), while `nix flake check` runs concurrently with the test/TLA/web checks and its log is printed after both sides settle; failure of either side fails the step.

## Implementation status

Implemented: the HTTP API, MCP adapter, local and nspawn runners, session persistence, explicit resume, terminal-task follow-up instructions, repository workspace editing, and a development-only web UI.

GitHub access is optional and default-off. Tasks receive their workspace through a normal HTTPS Git clone and run ordinary `git` commands plus `create-pr` through the credential gateway; agents hold no GitHub credentials, and the gateway injects GitHub App installation tokens and enforces selected repositories, branch pushes, and pull-request creation. Task creation accepts `repository` as a canonical GitHub URL and optional `publication.mode` (`create_draft_pr` or `create_pr`) to append PR creation instructions to the task prompt. The legacy broker publication flow is disabled in this deployment. The gateway consumer validates its client key ownership and mode, its certificate and CA file modes, the key parent directory, and absolute curl/git executable paths before gateway operations; see [deploy.md](./deploy.md). ADR-0033 and ADR-0034 remain Proposed; configured runtime behavior does not make them Accepted. See [deploy.md](./deploy.md) and [http-api.md](./http-api.md) for the current gateway and task flow.

Not complete: public ingress, task filesystem/process isolation outside the loopback-only network policy, automatic retention deletion, manual record clearing, and production web hosting. Failed-record recovery is an explicit single-task command; see [cleanup.md](./cleanup.md) and [reconciliation.md](./reconciliation.md).

## Open decisions

See [docs/adr/README.md](./adr/README.md) for the authoritative ADR status index. As of the current tree, ADR-0007 (remote MCP authentication), ADR-0008 (task egress isolation), ADR-0033 (GitHub App write broker/publication), and ADR-0034 (credential-aware gateway) remain Proposed; ADR-0010 and ADR-0020 are Rejected, ADR-0021 is Superseded, and the remaining ADRs are Accepted within their recorded scope.
