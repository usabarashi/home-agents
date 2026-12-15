# GitHub App broker acceptance checks

ADR-0033 remains **Proposed** and publication is disabled by default. The checks
below must be completed against a disposable GitHub App installation and test
repositories before write enablement is considered.

## Configuration

1. Create one GitHub App with `Contents: Read and write`, `Pull requests: Read
   and write`, `Administration: Read`, and no `Workflows`, `Secrets`, or write
   `Administration` permission.
2. Install it with `Only select repositories` on a disposable organization and
   test repository. Confirm a repository outside the selected set is rejected.
3. Provision a root-owned `0400` private key outside the Nix store, or an
   encrypted systemd credential. Configure `services.inner-loop.githubBroker`
   with the App ID, numeric installation ID/account ID/login, and a chosen
   operator user.
4. Start the broker and confirm:
   - only the broker unit has the credential in its credential directory;
   - request and operator sockets are owned by the broker user/group with mode
     `0660`;
   - API and runner identities cannot read the credential or key source;
   - the API user can connect to the request socket, the operator user can use
     the operator socket, and a different UID is rejected;
   - no token, App JWT, or private key appears in logs, process arguments,
     workspace files, `.git/config`, SQLite metadata, or audit records.

## Repository and snapshot checks

- Unselected public repository resolves as read-only and can be cloned without
  credentials; publication is rejected.
- Unselected private repository is denied and does not fall back to anonymous
  access.
- Rename/transfer/same-name recreation, suspended installation, `All
  repositories` selection, and removal from the deployment allowlist fail
  closed on resolve, revalidation, resume, workspace access, and publication.
- New files require an explicit inclusion manifest through the operator
  `include` command; untracked files, `.gitignore`/index manipulation,
  symlinks, hardlinks, special files, nested repositories, submodules, and
  workflow changes are rejected.
- Existing workflows remain unchanged; a repository whose branch pushes can
  execute untrusted code with secrets or persistent runners is not
  publication-eligible.

## Ruleset and policy checks

Build disposable repository and organization rulesets and run the real
acceptance test for each before enabling publication:

- base/default branch denies the App both direct updates and merges, even when
  normal merge conditions are satisfied;
- force-push and branch-deletion prohibitions have no App bypass actor;
- the scoped `inner-loop/**` restrict-updates exception allows only the write
  App to update task branches and does not weaken base protection, force-push,
  or deletion rules;
- effective bypass actors and rule details are visible through the verification
  token; missing, unsupported, or changed policy data fails closed;
- verification is repeated immediately before each external write.

## Publication and recovery checks

- Publication request captures the snapshot synchronously and returns a
  `commit_pending` operation without waiting for GitHub fetch/commit
  preparation; `snapshot_ready` appears only after commit/tree persistence.
- Broker restart resumes `commit_pending` preparation from the immutable
  snapshot; interrupted `snapshot_pending` capture fails closed and is never
  silently recaptured from the live workspace.
- Workspace edits and resume/message requests are rejected with
  `publication_preparing` while snapshot capture is in progress and are allowed
  after the immutable snapshot is captured.
- Inclusion manifest and preparation generation survive restart; a stale
  worker cannot overwrite a newer generation or invalidate review binding.
- Operator approval is required and single-use; approval expiry, workspace
  mutation, commit/tree mismatch, and base advancement invalidate it.
- First publication creates a branch from the approved base SHA and a draft PR
  with fixed commit/PR templates; follow-up publication reuses the branch and
  PR without overwriting operator-edited title/body.
- Concurrent branch creation/update, stale expected old SHA, force-push,
  deletion, closed/merged/retargeted PRs, and changed base SHA produce
  `publication_conflict` without blind retry or overwrite.
- Unknown push/PR outcomes remain blocked for operator reconciliation; restart
  performs read-only reconciliation and never duplicates a PR or creates a new
  write.
- Audit records include authenticated requester/operator IDs, approval and
  consumption/revocation times, repository/installation identity, snapshot and
  commit/tree digests, each external operation result, and recovery results.

## Public read-only mode checks

- Broker starts with `mode = "public-read-only"` and no App ID, private key,
  installation, or operator socket; request socket works and no operator socket
  is created.
- Public repository resolves and checks out anonymously as a read-only binding;
  private, missing, renamed, visibility-changed, rate-limited, and API-error
  cases fail closed without credentials. GitHub requests carry no Authorization
  header.
- Publication request is rejected before snapshot or operation creation;
  workspace save/edit returns `workspace_read_only`; prompt-only tasks continue
  to work.
- Switching an existing GitHub App broker database to public-read-only mode
  cannot revalidate or publish old editable bindings or pending publications.

## NixOS integration checks

On a Linux KVM-capable test host:

- run the module test with the broker enabled and verify UID/socket/credential
  isolation and checkout-root permissions;
- verify broker restart recovery, agent restart with pending publication
  blocked, and complete uninstall/removal behavior;
- verify systemd credential rotation requires restart and revocation/incident
  steps invalidate approvals and stop publication.
