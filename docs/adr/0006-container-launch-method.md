# ADR-0006: Container launch method

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-12-02
- Source: Implementation brief sections 5.3, 8.2, and phase (b)
- Deciders: User (on acceptance)

> The container launch method is undecided. This ADR defines the comparison and the temporary seam for phase (b); it does not select `nixos-container` or a prebuilt `systemd-nspawn` template.
>
> Implementation status (current): the nspawn runner and root helper use a prebuilt container rootfs and one uniquely named transient systemd service per launch through the systemd D-Bus `StartTransientUnit` method; resume/retention/fence behavior is specified by ADR-0022.

## Context

Phase (b) replaces the local process runner with an nspawn container per task while keeping the HTTP API and runner contract stable. The container must mount one trusted task repository, start Pi, expose logs, report Pi's exit, stop on cancellation or timeout, and be removed after the task. The module and tests must work on the Mac-hosted aarch64 VM and on the eventual x86_64 server. The flake evaluated by `nixos-container create --flake` is the managed home-agents configuration; the task repository is a separate bind mount, not the flake input.

The two candidates have different operational shapes:

- `nixos-container create --flake` asks NixOS to evaluate the managed home-agents flake configuration and create a managed container per task; the task repository is only a workspace bind mount.
- A predefined container template started with `systemd-nspawn` uses a prepared root filesystem and runtime mount/network setup.

## Confirmed constraints

- Use a NixOS Container (nspawn) as the default isolation environment. Do not introduce microvm.nix in the initial implementation.
- The managed home-agents flake must build for aarch64 and x86_64.
- Bind-mount the task repository into the container.
- Do not pass secrets into the container. Credential injection belongs to the egress proxy in phase (d).
- Container creation and destruction must be covered by an automated VM test where the environment permits.
- The launch method is a proposal until the user confirms it.

## Proposal

### 1. Keep the backend seam

Implement a `ContainerBackend` interface with operations for create, start, wait for Pi exit with its exit status, stop, destroy, and log collection. The HTTP API and task state machine must not depend on which method is selected. The wait operation returns Pi's exit status or terminating signal and whether the backend's deadline fired. The runner combines that result with its own recorded stop reason (cancellation or timeout) to decide the task result; cancellation and timeout must not be inferred from the signal alone. Either the runner owns the deadline and records `timeout` before calling `stop`, or the backend owns the deadline and reports it through the wait result so the runner records `timeout`.

The existing `RunnerSpawn`, `RunnerStop`, and `RunnerTarget` remain the runner-facing seam. `ContainerBackend` sits below an nspawn implementation of that seam; it must not introduce a second, competing abstract target. Before the nspawn implementation, `RunnerTarget` must stop carrying a local `ProcessHandle`, or make that payload backend-specific. The nspawn target should carry the container identity and a wait action instead.

### 2. Comparison criteria

Collect the following in the spike before selecting a method:

| Criterion | What to measure |
| --- | --- |
| Cold start | Time from request to Pi process start, including flake evaluation if any |
| Warm start | Same, with all inputs cached |
| Reproducibility | Whether the container configuration is derived from the locked flake |
| Cleanup | Cost and reliability of removing mounts, network state, and root filesystem |
| Mount handling | Bind-mount behavior for the workspace and log directory |
| Networking | Fit for `privateNetwork` and the future egress proxy |
| Testability | Ability to create and destroy a container inside `nixosTest` without host side effects |
| Architecture | Behavior on aarch64 and x86_64, including cross-evaluation |
| CPU enforcement | How per-task CPU limits are applied and observed inside the container |
| Memory enforcement | How per-task memory limits are applied and observed inside the container |
| Timeout enforcement | Whether the runner or the container backend owns the deadline, and how it interrupts Pi |

Do not record invented measurements. The spike records commands, environment, and observed results.

### 3. Temporary implementation rule

Until the spike and user decision finish, implement one backend behind the interface and mark it temporary in code and documentation. Do not make it the default production configuration. The local runner remains the phase (a) path.

### 4. Module boundary

The NixOS module owns configuration, service wiring, and the container backend choice. It must not embed secrets. The runner receives only the container identity, the wait operation (exit result plus deadline-fired flag), stop/destroy operations, and log handles through the existing seams.

Do not inherit host authentication variables such as `AGENT_GH_OP_REF` into the container. Phase (b) has no egress proxy yet; the container gets neither Pi host auth nor GitHub credentials. The `nixosTest` uses a fake Pi and must not depend on the user's host authentication.

### 5. Container lifecycle and cleanup

Proposal: `stop` (if needed), `wait` for Pi, collect the task's logs, `destroy` the container, and only then emit `TeardownComplete`. A destroy failure is reported as `teardown_error`; the task must not appear cleanly cancelled while its container is still present.

The workspace mount is task-specific. If a declarative `bindMounts` entry is used, it must be generated per task; a runtime `--bind` flag is the alternative. In either case, keep the workspace-root check and the documented TOCTOU window; do not widen the mount to the host workspace root.

Mount the log directory only for the task being run, not the entire log root. The host runner currently writes JSONL logs; a container mount is needed only if the container produces files that the host cannot collect through the wait/log stream.

## Security-first helper contract

This is a proposal for phase (b), not a selection of the launch method.

- The API and runner remain the unprivileged `home-agents` user. Only a root-owned helper creates, starts, waits for, stops, and destroys containers.
- The helper is socket-activated on a root-owned Unix socket. It checks the peer UID with `SO_PEERCRED`; only the `home-agents` UID may connect.
- Requests contain only a fixed operation and a validated task ID. The helper derives the workspace from a root-managed parent directory; the API cannot supply an arbitrary host path. The path used for validation and the path passed to the mount must be the same already-open directory entry, not a re-resolved string.
- The configured workspace root is used without symlink resolution; every path component from `/` through the root is checked with `lstat` before creation, so a symlinked or writable ancestor is refused rather than followed. The rootfs, systemd-nspawn flags, network profile, and resource limits come from a root-managed fixed profile. Requests cannot override mounts, environment, capabilities, or command arguments. The fixed profile uses `privateNetwork`; containers must not start with the host network or unrestricted outbound access, even before the phase (d) egress proxy exists. The nspawn profile disables external settings with `--settings=no` and runs the task as the fixed in-container user `1000`. This container UID is distinct from the helper client UID used for peer authentication. The host task workspace must be writable by container UID `1000`; provisioning must establish that ownership without granting the container access to a wider directory.
- Normal Pi exit is observed by `wait` first; cleanup does not call `stop` first. Cancellation uses `stop` then `wait`. Both paths drain stdout/stderr before destroy.
- The lifecycle order is stop when needed, wait, collect logs, destroy, then `TeardownComplete`. A destroy failure is `teardown_error`; the task must not be reported as cleanly cancelled while the container remains.
- The nspawn backend stays disabled by default until the VM test covers unauthorized-UID rejection, workspace substitution rejection, blocked egress, cancellation, and cleanup after helper restart.

### Helper wire protocol

The helper protocol is a JSON object contract. A request contains exactly `op` and `task_id`; `op` is one of `start`, `wait`, `stop`, or `destroy`. Unknown operations, extra fields, and invalid task IDs are rejected.

Each Unix stream connection carries one newline-delimited JSON request. The helper checks the peer UID before reading it; unavailable or mismatched credentials close the connection without a response. Lines longer than 64 KiB are refused, concurrent connections are bounded, and reading, handling, and sending the response share a deadline. A blocked wait can therefore occupy its connection slot until the deadline; this is the current concurrency model. The service configures the deadline, with a default of 30 seconds and a maximum of one hour. A client that expects a longer-running task should poll with repeated wait calls rather than depend on one blocking wait. A timeout response or EOF before the wait response is retryable: the client should reconnect and issue wait for the same task, not restart it. The requested timeout must fit the platform Int when converted to microseconds; the effective maximum is the smaller of one hour and that bound.

A systemd-activated helper may instead inherit its listening socket. It accepts only file descriptor 3 with `LISTEN_FDS=1` and a matching `LISTEN_PID`, verifies that the descriptor is a stream socket, sets non-blocking and close-on-exec, and then skips lock, bind, socket ownership, and unlink. Startup without activation takes an advisory lock on a sibling lock file, so competing helpers cannot race stale-socket removal and bind. The socket path is checked before bind: a non-socket path is refused, a live socket is detected by connecting to it, and a stale socket is removed. The containing directory is checked before bind, and a temporary restrictive umask covers only the bind; the process umask is restored immediately afterward. A bind failure does not remove a foreign socket. The socket is root-owned with mode `0660`; the containing directory must be root-owned and not group- or world-writable. If startup fails after a successful bind, the socket file is removed. The slot is held across a masked accept-to-fork handoff; the child runs under restore. Only live worker thread IDs are tracked in a TVar; worker registration and gate opening are one STM transaction. Completion removes the worker and publishes its done signal atomically. Shutdown cancels the live workers and waits for their finalizers before listener teardown. Transient accept errors are retried with backoff; listener-fatal errors are rethrown. Startup nests listener close, successful-bind cleanup, and umask restoration so a bind failure cannot unlink a foreign socket. The NixOS service must set the socket owner and enable the protected-directory check; tests may disable both. The configured GID must not be the reserved `(gid_t)-1`, the client UID must belong to that GID, and the parent directory must be traversable by the client. Startup does not resolve supplementary group membership; the operating system enforces it through socket ownership and permissions. Provisioning must therefore verify the service user can actually connect. Failures use fixed codes such as `invalid_request`, `not_found`, `not_ready`, `already_started`, `start_failed`, `wait_failed`, `stop_failed`, `destroy_failed`, and `timeout`. A start reserves its task ID before running the external start action, so concurrent starts cannot launch two containers. Stop and destroy atomically move the task to an in-progress state before running their external action, so concurrent calls do not execute the action twice. A `Left` result means the start action definitely did not launch a container; only then is clearing the reservation safe. An invalid container ID returned by `helperStart` is treated like an ambiguous launch: the reservation stays in `not_ready`, and the helper does not call destroy because the rejected value is not a trusted container handle. If `helperStart` throws or is cancelled, the outcome is also ambiguous: the reservation stays in `not_ready` and later starts are refused for the lifetime of this helper process, while the exception is rethrown. Wait is allowed while the task is `Running`, `Stopping`, or `Stopped`, so cancellation can stop first and then wait for the exit status. A synchronous exception from wait returns `wait_failed` and does not change the task state. A synchronous exception from stop or destroy returns its fixed failure code but is not treated as a `Left`: the state stays in `Stopping` or `Destroying`, and retrying the same stop or destroy returns `not_ready`. Wait remains allowed in `Stopping`, but not in `Destroying`. Asynchronous exceptions, including the request deadline, are rethrown and likewise leave the in-progress state. The reservation is in memory, so a helper restart loses it. The implemented reconciliation uses one uniquely named transient systemd service per launch, started through the systemd D-Bus `StartTransientUnit` method, with `Creating` persisted before spawn and `Running` persisted after the unit is confirmed. A `.accepted` marker records that systemd accepted the start job. Because job acceptance is not confirmation that the unit exists, a `Creating` record is removed only when the marker matches the generation and every D-Bus `GetUnit` probe reports `NoSuchUnit`; a present unit, an unknown probe result, or a missing marker preserves the reservation. Restart recovery matches the recorded unit and the `HOME_AGENTS_GENERATION` unit environment; `Running` records also require the stored `InvocationID`. The recovered launch is represented as a `DestroyFailed` slot in nspawn, but the helper process has no live entry for it. Start is delegated to nspawn and returns `not_ready`; wait and stop return `not_found` without calling nspawn, so they cannot stop a newly started same-ID container; destroy is delegated to nspawn, which stops the matched unit and removes the workspace. Workspace creation walks from an opened root descriptor with per-component `O_NOFOLLOW` opens and `mkdirat`, so creation is relative to the validated parent. Later launch and cleanup resolve the workspace pathname; this is accepted because every ancestor is root-owned and not group- or world-writable, leaving only root/helper mutation, which is inside the trust boundary. Corrupt records are skipped during scanning; mismatched or unmatched records preserve the reservation and block new work. State writes currently use a temporary file, flush, and rename without `fsync`, so a host crash can lose the latest record even though a helper restart preserves it. The workspace is derived from the validated task ID and managed root, never from persisted JSON. The helper service and container units have separate lifetimes, so restarting the helper does not stop running containers. A stop or destroy action that returns `Left` restores the prior state; a `Left` must mean no side effect occurred. A successful destroy removes the entry only if it still owns the same container ID. An explicit nspawn destroy that cannot confirm termination or workspace removal moves the slot to `DestroyFailed` instead: `start`, `wait`, and `stop` return `not_ready`, `destroy` may retry, and the reservation remains until a retry confirms both termination and workspace removal; a workspace removal that fails partway may have already deleted some files, so the guarantee is the reservation and retry path for explicit destroy, not preservation of workspace contents. Automatic cleanup paths release their reservation after attempting removal. The helper-held workspace directory is removed before its reservation is released, including cleanup retries and failed publications, so a new start cannot observe `workspace_exists` for a directory that the helper is about to delete. The nspawn action layer reserves the task ID before spawning and tags each launch with a generation, so a late destroy cannot remove a restarted same-ID container. Process creation is masked without restore so a child cannot be created without a handle; a stalled exec therefore delays cancellation of that start. Success requires a confirmed reap; a signal error may still succeed if the child is then observed to exit. Stop/destroy do not report success without that confirmation.

The wait action may be called repeatedly and concurrently, including while a stop is in progress. It must retain the container's exit status rather than consume it, and repeated waits after exit must return the same code and signal. It must not require the container process to still exist in order to return a recorded result. A wait is bound to the launch current when the request is accepted. If that launch has a recorded exit, the accepted wait returns it even if destroy or a same-ID restart completes before the response. For a new wait, `Destroying` returns `not_ready`; after destroy and before restart, the missing-task rule applies; after restart, the new launch does not reuse the previous result. If no result can be recovered, wait returns `Left`, which becomes `wait_failed`. The helper does not need to retain results indefinitely by task ID.

Responses use `op` and only the fields for that operation:

| `op` | Fields |
| --- | --- |
| `started` | `container_id` |
| `exited` | `exit_code`, optional numeric `exit_signal` (Linux signal number 1-64; `null` for normal exit) |
| `stopped` | none |
| `destroyed` | none |
| `failed` | `message` |

`container_id` is a container identifier with a restricted character set. `failed.message` is a short opaque failure code, not a free-form error message. Both must not contain host paths, environment values, command lines, or other internal details.

## Alternatives

- Run Pi directly in a local directory for phase (b). This does not meet the isolation goal and is only the phase (a) path.
- Use one shared long-lived container for multiple tasks. Simpler startup, but weak isolation and cleanup; not suitable for untrusted repositories.
- Use a VM per task instead of a container. Stronger isolation, but outside the brief's default and too slow for the phase.

## Consequences

- The selection affects startup latency, cleanup complexity, and the `nixosTest` design.
- A backend seam adds a small abstraction cost but prevents the HTTP and persistence layers from depending on NixOS-specific behavior.
- The egress proxy and `privateNetwork` design depend on the selected networking model; deferring the selection keeps those details open.

## Open questions

1. Is per-task `nixos-container create --flake` fast enough with a warm Nix store?
2. Can a prebuilt `systemd-nspawn` template bind-mount the workspace and enforce `privateNetwork` without host-side races?
3. How should container IDs be persisted and reconciled after a host restart?
4. How are container logs collected when the container is removed immediately?
5. Which method is testable on the Mac-hosted aarch64 VM and on x86_64?
6. If `destroy` fails and `TeardownComplete` must therefore be withheld, how should the runner retry or report the surviving container?
7. Should the workspace mount be a generated declarative `bindMounts` entry or a runtime nspawn flag?
8. How is Pi's exit status read from inside the container: direct Pi exit, `systemd-run --wait`, `ExecMainStatus`, or another mechanism?
9. How are CPU, memory, and timeout limits enforced: nspawn settings, systemd cgroup properties, or runner-side controls?

## References

- `docs/implementation-plan.md`
- `docs/adr/0004-github-token-and-resource-defaults.md`
- `docs/adr/0005-pi-invocation.md`

## Acceptance scope (ADR-0027)

Accepted as the current nspawn launch method. It does not claim container isolation or egress safety; the local runner remains trusted-development-only.
