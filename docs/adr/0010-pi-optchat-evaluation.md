# ADR-0010: pi-optchat evaluation

- Status: **Rejected** (not adopted; evaluation recorded in ADR-0027)
- Date: 2026-12-11
- Source: Implementation plan M7 (phase g)
- Deciders: User (on acceptance)

> This ADR records an evaluation. It does not adopt `pi-optchat`, select a
> profile policy, or change the task state machine or the HTTP contract.

## Context

M7 asks whether `pi-optchat` can keep a conversation across disposable
execution environments, whether its storage can be replaced, whether the
summary model can be changed, and how profiles relate to parallel tasks.
ADR-0001 leaves the profile policy undecided and does not make a profile a
required part of an attempt.

The evaluation must not turn those open questions into decisions. Adoption
remains a proposal until the user accepts it.

## Confirmed constraints

- Task environments are disposable; conversation state must live outside the
  environment.
- `pi-optchat` allows one Pi process to own a profile at a time. Another Pi can
  join as a connected window, but it is not a second writer.
- A profile is not part of the HTTP API unless adoption is accepted. ADR-0001
  options P1, P2, and P3 remain undecided.
- The evaluation may use a real model provider, but must not put credentials,
  prompts, or session data in logs or the repository.

## Evaluation

### Environment and method

- Pi 1.8.0 and `pi-optchat` 0.12.11 on a local macOS host and on a NixOS
  26.11 x86_64 server.
- On the server, `pi-optchat` was installed into a temporary Pi agent
  directory, separate from the service's normal settings. `OPTCHAT_HOME`
  pointed at a directory outside the disposable workspace.
- The server evaluation also ran inside temporary NixOS nspawn containers.
  `OPTCHAT_HOME` and the session directory were bind-mounted from the host;
  the containers used host networking. Earlier containers were destroyed and
  a new container read the same bind-mounted directories.
- A profile used `opencode-go/deepseek-v4.1-flash` for both the main and
  compactor roles.
- Headless runs used `pi -p` with `pi-optchat` loaded (explicitly on the local
  host, from the temporary agent directory on the server) and
  `--optchat-profile`. Built-in tools, MCP, skills, prompt templates, and
  context files were disabled to limit the test to conversation state.
- The workspace directory was deleted between runs. A later run ran from a
  different directory and asked for the marker stored in the earlier run.
- The local Pi wrapper's Seatbelt profile blocked the profile's Unix socket,
  so the local evaluation ran with its sandbox disabled. The server tests used
  a host process and a temporary nspawn container. These are test harness
  limitations, not proposed deployment configurations.

### Results

1. **State survived workspace deletion and container replacement.** On both
   hosts, the first run stored a test marker; after deleting the workspace, a
   new run in a different directory returned that marker. A third temporary
   nspawn container, created after destroying the earlier containers, read the
   same bind-mounted profile and session directories and returned the marker.
   Because both directories were mounted, this run does not identify which
   store supplied the marker. The profile's `main/`, `tree/`, `view.json`, and
   configuration files remained under `OPTCHAT_HOME`, outside the deleted
   workspace.

2. **Pi session resume is tied to the original working-directory path.** A Pi
   session saved under `--session-dir` survived outside the workspace, but
   `--session` refused to load it after its stored working directory was
   deleted (`Stored session working directory does not exist`). Recreating the
   same directory path allowed the session to load, and the model returned the
   marker. This was observed locally and on the server. Profile memory and Pi
   session files therefore have different path requirements: the former
   follows `OPTCHAT_HOME`, the latter records the working directory.

3. **The compactor model is configurable per profile.** `pi-optchat/files`
   changed the profile's compactor to `opencode-go/deepseek-v4.1-flash` on the
   local and server-host runs. A message longer than the summary leaf limit
   caused a compactor call, and `usage.jsonl` recorded the `compactor` role
   with that provider and model. The test used the same model for the main
   role, so it did not compare main model behavior before and after the
   change.

4. **The `Store` seam exists but was not exercised against a hosted store.**
   `pi-optchat` documents a `Store` interface and a `SqliteStore` for a
   Durable Object's SQLite. The host supplies the database and a synchronous
   read function, and can supply an external image store. The local test did
   not run a Durable Object or another edge-managed database. A hosted store
   would need to carry the log, tree, view, and images, plus a lease or
   fencing if more than one writer can reach it. Profile-local files such as
   runs, recovery journals, imports, usage, settings, and `AGENTS.md` stay
   outside that seam.

5. **A profile is documented as a single-writer resource.** One Pi process
   owns a profile; a second interactive Pi joins it as a connected window, and
   a headless run joins by default. Contention was not exercised, so this
   finding is from the documented lock behavior. Sharing one profile across
   parallel tasks therefore needs an explicit exclusion policy. P1 (fresh
   profile per attempt) and P3 (profile per task, reused on resume) remain the
   plausible policies; P2 (one main profile plus subagents) needs write
   exclusion and is more complex.

## Limitations

- The nspawn test bind-mounted `OPTCHAT_HOME` and the session directory from
  the host. It did not verify a volume manager, container-local persistent
  storage, managed-volume detach/reattach, or host-crash recovery.
- The container recall could be satisfied by either bind-mounted directory; it
  did not isolate session-file resume from profile recall.
- The evaluation did not test a Durable Object, Cloudflare storage, or another
  edge-managed database.
- It did not run a full home-agents task, a long agent turn, subagents, an
  import, or concurrent profile contention.
- Execution isolation was not evaluated: the local run disabled the Seatbelt
  sandbox, the server host run used a host process, and the nspawn container
  used host networking and bind mounts.
- Only one model provider was used. Cost, latency, and summary quality are not
  representative of every provider.

## Recommendation

Do not adopt `pi-optchat` for home-agents yet. Keep this ADR `Proposed` and
`pi-optchat` optional.

If adoption becomes desirable, the evidence points to these conditions:

- Keep `OPTCHAT_HOME` outside the disposable workspace and back it up. For
  session-based resume, also retain the Pi session file and restore the
  working-directory path recorded in it; backup and restore were not tested.
- Prefer P1 or P3 and enforce one writer per profile. Do not share a profile
  across parallel attempts.
- Preserve or recreate the original working-directory path before resuming a
  Pi session, or use a mapping to mount the workspace at the recorded path.
  Profile memory alone does not satisfy a session resume that needs Pi's
  session file.
- Keep any profile key internal to the runner. Do not add it to the HTTP or
  MCP contract while adoption is undecided.
- Repeat with a real persistent volume and a container/session-resume check
  that cannot be satisfied by profile memory.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Adopt one profile per attempt (P1) | Parallel-safe and avoids stale context, but a fresh attempt does not inherit the prior profile's memory; Pi session resume is separate |
| Adopt one profile per task (P3) | Later attempts can reuse task profile memory, but must not write to the profile concurrently; Pi session resume is separate |
| Share a main profile and use subagents (P2) | One continuous conversation, but requires write exclusion and a more complex runner |
| Do not adopt `pi-optchat` | No profile storage or lock policy, but home-agents keeps its existing session model |

## Consequences

- The evaluation provides local and server-host evidence for persistent
  profile storage and a configurable summary model, plus bind-mounted nspawn
  evidence that state survived container replacement. It does not establish
  production storage.
- A future resume implementation must account for Pi's working-directory
  check, not only for `OPTCHAT_HOME`.
- Profile policy and storage backend remain open; no state-machine or API
  field is added by this ADR.
- A real persistent-volume and container-isolation evaluation is still required
  before adoption.

## Open questions

- Should profiles be fresh per attempt (P1) or reused per task (P3)?
- If a profile is reused, how should the runner enforce one writer and handle
  a stale lock after a crash?
- Is `SqliteStore` with a hosted database sufficient, or does the deployment
  need a different `Store` implementation and lease?
- Which summary model and thinking level should a profile use, and what is
  the cost and quality trade-off?
- Should the profile key ever become visible outside the runner?

## References

- `docs/implementation-plan.md`, M7 and G6
- ADR-0001, task state machine
- `pi-optchat` storage, core, and Durable Object documentation

## Status note

The evaluation remains valid, but adopting `pi-optchat` for the current scope is rejected (ADR-0027). This is not a rejection of the evaluation work.
