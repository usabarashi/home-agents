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

This provides `cabal`, `ghc`, `nodejs_22`, `sqlite`, `tlaplus`, and related tools. The Haskell core is in `backend/`.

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

Do not edit the lockfile by hand.

## Local runner

`InnerLoop.Runner` starts one process per task, streams JSONL stdout and stderr into the store, records exit codes, enforces the timeout and concurrency limit, and kills the process group on cancel. The local runner uses host Pi authentication and is limited to trusted local repositories. A repository allowlist selects a checkout; it is not a filesystem sandbox. JSONL logs and per-task Pi session data are written under the configured log root (default `var/inner-loop`); the invocation proposal is in [`ADR-0005`](./adr/0005-pi-invocation.md). Success detection currently uses exit code 0; the final-message check remains unverified.

## Cleanup dry run

Retained artifacts can be inspected with the operator-only command documented in [cleanup.md](./cleanup.md). It is read-only and does not delete anything.

## NixOS module and VM tests

`nix/module.nix` provides the NixOS service definition. It exposes `max_concurrency`, `cpu`, `memory`, `timeout`, `model`, API address/port, workspace/log roots, `databasePath` (default `${home}/state.db`; set it to null for in-memory metadata), `writeRepositories`, and the runner backend. The nspawn runner is available when `services.inner-loop.containerHelper.enable = true`; it starts each task through the root helper and its systemd socket. The backend remains opt-in. The service runs as the dedicated `inner-loop` user with `HOME` defaulting to `/var/lib/inner-loop`; place Pi authentication there, or set `services.inner-loop.home`. The default `piPath = "pi"` requires either an absolute path or a package containing `pi` in `services.inner-loop.extraPackages`. Host-user `~/.pi` is not visible because `ProtectHome` is enabled. A `HOME` setting does not carry an interactive 1Password CLI session; provision non-interactive `op` authentication separately for the service user.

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
scripts/check-repository-startup-tla.sh
scripts/check-repository-startup-mutations.sh
nix flake check
```

The default configuration uses two tasks and three attempts. The small configuration uses one task and two attempts for quick iteration. The trace replay script dumps the small state graph, converts labeled action edges into JSONL, and replays them through the Haskell store and transition API; unsupported action edges are an error. The mutation script injects a direct queued-to-interrupted transition and a terminal rewrite, and verifies that TLC rejects both. `nix flake check` runs the Haskell test suite and TLA+ checks, and `.github/workflows/ci.yml` runs the Haskell tests, trace replay, startup model, and mutation checks.

## Open decisions

The source memo leaves several items undecided. Do not settle them unilaterally. Keep drafts in ADRs marked as proposals and wait for the user's confirmation.

- Task state machine (restart behavior, parallel tasks and pi-optchat profiles)
- Completion notification (polling is settled; the notification protocol is not)
- pi-optchat adoption and storage design

See the decision gates in [the implementation plan](./implementation-plan.md#6-open-decisions-and-gates).
