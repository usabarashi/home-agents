# Design Draft: Task Attachments (Images)

- Status: Draft (not decided; for pre-implementation discussion, not an ADR)
- Date: 2026-12-22
- Scope: HTTP API / local runner / nspawn runner / Web UI / MCP adapter

> This is a design draft, not a decision. Before implementation, verify the items in
> "Pre-implementation verification items" and revise this document based on the results.
> Unverified points, such as Pi's `@file` behavior, are explicitly stated as design
> assumptions.

## Background and Current State

home-agents accepts task input only as a text `prompt`.

- `POST /v1/tasks` and `POST /v1/tasks/{task_id}/messages` accept only `prompt`
  (128 KiB limit).
- The request body limit is 256 KiB (2 MiB only for workspace file saves).
- The Web UI supports only prompt input and text editing of the workspace; there is no
  path for file selection or pasting.
- The MCP adapter's `start_task` and follow-up tools also accept only `prompt: string`.
- The runner writes the prompt to a file and starts Pi with
  `pi ... -- @<promptFile>`.
- The nspawn helper receives requests as single-line JSON over a Unix socket, with a
  64 KiB limit per request. The helper root is owned by root with mode 0700, and the API
  process cannot write to it.
- The workspace file API is for viewing and editing UTF-8 text up to 96 KiB and cannot be
  used to submit binary attachments.

Even with a multimodal model configured, the input path is text-only, so images cannot
be passed directly to the model. The goal is to allow attaching images and screenshots.

## Goals (v1)

- Attach images when creating a task and when sending follow-up messages.
- Attachments are passed to Pi per execution (per attempt) and treated as Pi `@path`
  inputs.
- Attachment metadata appears in task history, session details, and the Web UI, and the
  content can be retrieved from the API.
- Works with both the local runner and the nspawn runner.
- HTTP API support is mandatory for v1; Web UI support is a v1 target.
- MCP adapter support is conditional: implement it only if client/transport and
  practicality verification passes. If MCP cannot support attachments, reject them in
  the input schema or with an explicit error rather than silently discarding them; MCP
  deferral must not block the HTTP API / Web UI release.
- Backward compatibility: valid existing requests remain accepted, existing database
  records are preserved, and text-only request acceptance and execution semantics are
  unchanged except for the logging/redaction and security-hardening changes in §7, the
  §2 request-validation hardening (including but not limited to duplicate-key
  rejection, nesting depth, token-count limits, rejection of noncanonical case variants
  of attachment-related fields, unpaired-surrogate rejection, `Content-Encoding` /
  transfer-coding restrictions; §2 is the authoritative validation contract), the §4
  resume capability check, and intentional MCP validation/transport hardening (request
  ID grammar, transport limits). Regression tests must include ordinary text-only MCP
  calls whether attachment support is enabled or deferred, and must distinguish
  intentional hardening from unintended compatibility regressions. Existing clients that do not send
  `attachments` are unaffected by the attachment schema itself. Regression tests must
  demonstrate that ordinary valid text-only requests retain their existing behavior.
- **Do not accept attachments when the configuration will not pass images to the model.**
  Silently dropping image input and letting the task succeed is not acceptable (see §4).
- The attachment feature is disabled by default. Until the target runner is implemented
  and verified, reject requests with attachments explicitly (see §9).

## Non-goals (v1)

- General binary files, PDFs, video, audio, and office documents.
- Text file attachments (include them in the prompt or place them in the workspace if
  needed). Leave room to add UTF-8 text in v2.
- Animated images (GIF, APNG, animated WebP) and multi-frame images.
- Streaming uploads, large files, and reuse via pre-upload.
- Adding authentication or authorization. As before, any client that can reach the API
  has full authority.
- Virus scanning or complete deletion of copies outside home-agents' managed storage
  (e.g., copies in Pi sessions or external traces). Raw image payloads must still be
  redacted from newly persisted home-agents logs (§7), and managed attachment copies
  remain subject to the retention and deletion requirements (§8).

## Proposed Design

### 1. Attachment Ownership Unit

Attachments belong to **input messages / attempts, not to the task**.

- Attachments supplied when creating a task belong to attempt 1.
- Attachments supplied in a follow-up belong to the new attempt.
- When starting an attempt, pass only the attachments belonging to that attempt to Pi.
  home-agents does not automatically resend attachments from earlier attempts.
- However, whether past images remain in the model's context when a Pi session is resumed
  depends on Pi's session and compaction behavior. Attempt-scoped filesystem isolation
  does not imply model-context isolation. Images retained in Pi session history may be
  included in subsequent model requests when a session is resumed. This is accepted for
  v1 (home-agents does not guarantee that past images are excluded from model context),
  and actual resume behavior must be verified (see Pre-implementation Verification Items).
- When retrying or resuming the same attempt, distinguish retry before delivery from
  resume after delivery: reuse the existing turn when delivery is confirmed, and
  require recovery or quarantine when delivery is uncertain so images are not duplicated
  in Pi history (see the delivery and replay safeguards in §3/§4).

### 2. API

Add an optional `attachments` array to `POST /v1/tasks` and
`POST /v1/tasks/{task_id}/messages`.

```json
{
  "prompt": "Fix the layout breakage in this screenshot",
  "attachments": [
    {
      "name": "screenshot.png",
      "media_type": "image/png",
      "data": "<base64>"
    }
  ]
}
```

- Attachment object schema: `media_type` and `data` are required nonempty strings;
  `name` is optional (e.g., clipboard images) but, if present, must be a nonempty string.
  Reject invalid types, null entries, and null `attachments` with 400. An
  `attachments: []` is equivalent to omission consistently across HTTP and supported
  MCP tools, including when the feature flag is disabled or the runner lacks image
  support; only nonempty arrays trigger capability checks for newly submitted
  attachments. The historical-image capability checks in §4 apply independently,
  including when `attachments` is omitted or empty. Reject `null` and malformed entries. Malformed attachment objects must never silently become
  text-only submissions. `attachments: []` retains the original 256 KiB wire-body limit
  just like omission, even if the empty array is padded with substantial whitespace.
- `data` is standard Base64 (with padding). Require the standard alphabet, canonical
  padding, and zero trailing pad bits, with no whitespace or ignored characters (note
  that some strict decoders still ignore CR/LF). Apply this consistently to HTTP and
  MCP. Reject JSON escapes within `data` before unescaping on both transports (unescaped
  ASCII Base64 is mandatory in v1). Reject invalid input with HTTP 400 for API
  validation failures, and the corresponding MCP validation error under the adapter's
  error-mapping contract for MCP; both reject before registration.
- `name` is display metadata and is never used as a path. Reject control characters and
  path separators, and enforce a length limit (255 bytes).
- `media_type` is allowlisted:
  - v1: `image/png`, `image/jpeg`, `image/webp`.
  - GIF is excluded until its animation handling is decided.
  - Reject APNG (PNG `acTL` chunk) and animated WebP (WebP `ANIM` chunk) in v1; accept
    only single-frame still images.
- After Base64 decoding, the server validates the bytes as follows:
  - Magic bytes match `media_type`.
  - Image container structure is validated, and bounded decoding detects corruption or
    truncation.
  - The image is single-frame. Reject multi-picture JPEG (MPO), WebP animation flags
    and `ANMF` chunks, and inconsistent animation metadata in addition to APNG `acTL`
    chunks. Do not rely on a decoder that silently returns only the first frame.
  - Limits on dimensions, total pixel count, decode-time memory, and processing cost
    (e.g., 8192 px per side, 33 MP total; tune to Pi's resize behavior during
    implementation). Account for decompressed metadata too: PNG compressed text/ICC
    profiles can expand substantially independent of pixel dimensions, so metadata
    parsing and decompression must fit the same memory/processing budgets during
    container inspection before pixel decoding.
  - Validation also limits request-processing concurrency (e.g., 2–4 concurrent
    attachment validations overall) so decode bombs or corrupt images cannot exhaust the
    API's memory or CPU.
  - Apply admission control or an aggregate memory budget **before buffering or parsing
    large request bodies**, covering body reads, JSON parsing, Base64 decoding, and image
    validation. A concurrency limit only around image validation is insufficient because
    multiple 16 MiB request bodies and their parsed JSON/Base64 strings could already be
    in memory. Prevent admission-control starvation: set a bounded body-read deadline,
    use a bounded admission queue or reject explicitly on overload, and guarantee
    reservation release on timeout, disconnect, cancellation, and parsing failure. Do
    not release capacity while associated work continues: a timed-out or disconnected
    request may leave a non-interruptible image decoder or background validation worker
    running. Hold reservations until that work has terminated and its buffers have been
    released, even if the HTTP handler has already returned. Also bound validation
    execution time and provide a termination mechanism for non-interruptible work
    (e.g., killable isolated workers), releasing capacity only after termination.
- Limits (v1 proposal):
  - At most 4 files per request.
  - At most 4 MiB decoded per file.
  - At most 8 MiB decoded total.
  - Enforce limits on Base64 string length before decoding as well, using padding-aware
    per-file decoded-length calculation before decoding and summing those decoded lengths
    against the 8 MiB limit; verify actual decoded lengths afterward. Independently
    encoded files have separate padding, so a naive aggregate encoded-length check would
    reject valid requests (e.g., two exactly 4 MiB files).
  - Raise the wire body limit to 16 MiB only on the affected routes (other routes remain
    256 KiB; workspace file saves remain 2 MiB). This must not relax the existing
    non-attachment request limit: `prompt` remains capped at 128 KiB, and the
    non-attachment JSON content remains capped at 256 KiB. Because whether `attachments`
    is present may not be known before parsing, use a 16 MiB hard streaming ceiling on
    affected routes and then apply the 256 KiB non-attachment validation, or require an
    explicit discriminator available before body reading. Preserve the aggregate
    admission budget in either case.
  - Measure the non-attachment limit deterministically from the actual received body
    bytes minus only the raw byte spans of validated Base64 payloads. Require unescaped
    ASCII Base64 payloads on the wire (mandatory in v1 across HTTP and MCP; remove the
    escape-overhead alternative) and validate the original JSON token lexically before
    unescaping or reserialization. Subtract only the Base64 characters between the
    opening and closing JSON string quotes; count the quotes, whitespace, field names,
    and all other JSON syntax toward the 256 KiB limit. Reject duplicate JSON keys that
    could make spans ambiguous (including escaped-equivalent duplicates), and require
    the original 256 KiB wire limit when `attachments` is absent. Reject duplicate `attachments` keys and duplicate fields
    within attachment objects before ordinary deserialization with HTTP 400, so
    last-key-wins decoding cannot silently drop attachments; apply equivalent
    validation wherever the MCP adapter controls JSON parsing. Require exact,
    case-sensitive schema field matching and reject noncanonical case variants of
    attachment-related fields with HTTP 400 (and equivalent MCP validation), even when
    the canonical field is absent, so a lone `Attachments` field cannot be ignored as
    unknown and execute without its intended images. Reject aliases that resolve to the
    same destination field before deserialization (e.g., `attachments` vs `Attachments`,
    `data` vs `Data`); raw-span accounting, schema validation, and registration must
    consume the same interpretation.
  - Abort the body read when the actual size exceeds the applicable hard limit during
    chunked reading, rather than checking only after receiving the full body.
  - Require exactly one complete JSON document per HTTP request / per MCP message
    frame: optional JSON whitespace then end of frame, enforce the wire-size limit
    through frame end, and reject trailing non-whitespace before registration. For MCP,
    this applies to each framed message, not transport EOF: a persistent stdio
    connection accepts successive independently framed JSON-RPC messages while rejecting
    trailing garbage or multiple documents within one frame.
  - Bound JSON parser resources: enforce nesting depth, token/container count, and
    parser allocation overhead during parsing (including duplicate-key detection and
    raw-span collection) before ordinary deserialization/constructing an unrestricted
    JSON tree, so adversarial nesting or millions of tiny values cannot exhaust stack
    or memory before attachment schema validation.
  - For v1, require an absent `Content-Encoding` header or explicit `identity`, and
    reject unsupported encodings with HTTP 415 before decompression/admission/body
    consumption consistently across proxy and API; ensure upstream middleware cannot
    transparently decompress unbounded input before admission control. For HTTP/1.1,
    permit only ordinary identity framing or a single `chunked` transfer coding; reject
    other transfer codings before decoding or buffering the body at every ingress layer.
    Also reject requests containing both `Content-Length` and `Transfer-Encoding`,
    conflicting/malformed `Content-Length` values, and repeated `chunked` codings at
    every ingress layer before forwarding or consuming the body. Apply the request-body
    limit incrementally to dechunked bytes and independently bound framing overhead. If compressed requests are ever supported, independently
    bound compressed and decompressed sizes and define which representation governs
    raw-span accounting and the 256 KiB non-attachment limit.
  - Add a configurable total storage quota for the attachment root and reject when space
    is insufficient (e.g., `507 insufficient_storage`). Enforce a configurable finite
    per-task cumulative byte limit as well, plus a configurable entry-count limit
    (including temporary and orphaned files, and directories unless the explicit
    empty-directory cleanup policy below is enforced) because many tiny valid images can
    exhaust blocks/inodes while staying below the byte quota. Include all attachment
    directories in entry-count accounting throughout their lifetime, or clean up newly
    created empty directories on rollback, recovery, normal retention, and deletion, so
    repeated failed or expired registrations cannot leak inodes. Use the same accounting
    definition for admission, reservation, recovery, and release. Apply atomic reservation and
    recovery accounting across all three dimensions: root-wide bytes, per-task bytes,
    and entry count. Distinguish logical-byte quota enforcement from physical free-space
    management, and handle `ENOSPC`/`EDQUOT` during writes and publication using the
    existing failure and recovery rules.
  - **Reserve capacity atomically and exclusively before writing, based on the validated
    size** (using a lock, TVar, etc.). Include in-flight registrations, temporary files,
    and recoverable files not yet represented in SQLite in the capacity accounting.
    Reserve the maximum simultaneously live bytes and entries throughout staging and
    publication (temporary file plus final link/copy, where applicable), or require
    same-filesystem atomic rename without additional temporary copies. Release
    reservations only after ownership transfers or cleanup completes.
  - A `TVar` only synchronizes within one process. Ensure exclusive single-writer
    ownership of the attachment root for the process lifetime, or use shared
    authoritative accounting that includes outstanding reservations with atomic updates
    and crash recovery. If using a file lock, refresh authoritative usage and reservation
    state while holding it so sequential writers cannot reserve against stale local
    counters.
  - Convert the reservation to used capacity when saving succeeds. On save failure,
    release the unused reservation for not-yet-created or unwritten parts only after
    the related write processing has terminated and remaining files' actual sizes have
    been confirmed; count only remaining files and retained directory entries as used
    capacity (keep files waiting for journal recovery, files whose deletion failed, and
    orphan files counted as used capacity). Unresolved empty directories whose rmdir
    failed or whose deletion durability is uncertain must remain charged against the
    entry-count limit or block new registrations until durable cleanup succeeds,
    regardless of the selected policy. For GC, rollback, and intentional deletion, keep byte/entry reservations
    until deletion durability is confirmed (unlink plus fsync of affected parent
    directories); if fsync fails, do not release until reconciliation, or block new
    reservations until startup capacity reconstruction completes. If inspection fails during cleanup or startup (e.g., permission or I/O
    error), fail closed: retain the unresolved reservation during runtime, never treat
    inaccessible files/directories as zero usage, and reject new attachment registrations
    if startup cannot establish reliable usage.
  - On process restart, reconstruct used capacity from actual files and actual retained
    directory entries before accepting new attachments, including unresolved empty
    directories charged against the entry-count limit or blocking new registrations
    until durable cleanup succeeds. Do this under exclusive ownership with no active
    registrations, or preserve and reconcile live reservations alongside actual files
    without double-counting. Require recoverable task ownership for every reservation
    and retained file (server-controlled directory structure or durable reservation
    metadata) so temporary, orphaned, and pre-SQLite files are attributed to the correct
    per-task quota; if attribution cannot be established, fail closed on affected
    admissions rather than counting those bytes only against the root-wide quota.
    Establish deletion durability before releasing capacity
    across restarts (e.g., reconcile durable pending-deletion records and fsync affected
    directories), or block admission until resolved; a process-only restart cannot
    prove an unlink is durable, so retain durable pending-deletion accounting until
    directory durability is established. Retained empty directories whose rmdir failed
    count against the entry-count limit until durable cleanup succeeds, or block further
    registrations until cleanup succeeds; apply the same rule during startup
    reconstruction, including repeated rollback with injected rmdir failures.
  - Checking free space only before and after writing allows concurrent requests to pass
    the limit at the same time.
  - This quota applies only to the canonical copies managed by the API (the attachment
    root). Helper copies and image data in Pi sessions are separate areas and are not
    limited by this quota. Helper copies must satisfy the mandatory helper-side storage
    exhaustion protections specified below. Apply existing filesystem capacity
    management or separate limits to Pi session data.
- Attachment IDs are generated by the server (e.g., `att_<random>`). The original file
  name is not used in the storage path.
- In v1, `prompt` remains required as before (empty is 400). Image-only submissions
  are not supported in v1; support in future versions remains undecided.

#### Failure Contract and Backward Compatibility

- Requests are all-or-nothing. There is no partial success where only some attachments
  are registered.
- Main HTTP statuses:
  - 400: `invalid_attachment` (bad Base64, name, or structure),
    `unsupported_attachment_type`, `too_many_attachments`, `invalid_request`
  - 413: `attachment_too_large`, `body_too_large`
  - 404: `attachment_not_found`, `task_not_found`
  - 503: `overloaded` (definite pre-registration rejection when admission control or the
    bounded queue is full). Unlike `registration_outcome_unknown` or ambiguous transport
    failures, this guarantees no registration occurred, so clients may retry after
    backoff.
  - 503: `attachment_validation_timeout` (definite pre-registration failure when the
    validation deadline expires or a stalled validation worker is terminated). No
    journal or registration is created; distinguish it from malformed-image rejection
    and `registration_outcome_unknown`; clients may retry after backoff.
  - 507: `insufficient_storage` (definite rejection when quota is exceeded or free space
    is insufficient before any journal is persisted)
  - 415: `unsupported_content_encoding` (non-identity `Content-Encoding`)
  - 500: `registration_outcome_unknown` (eventual registration is uncertain, including
    uncertain journal persistence, uncertain DB commit outcome, or a definite DB rollback
    after a durable journal was persisted where replay may still register the
    submission). Emit this whenever journal persistence is uncertain and reconciliation
    cannot establish a definitive outcome, even if the DB transaction never began.
    Clients must not automatically retry this outcome; follow the journal contract in §3.
    Retry guidance must distinguish recognized application error codes from HTTP status
    alone: unrecognized, missing, malformed, or intermediary-generated errors (including
    proxy-generated `503`/`504` after a successful upstream commit), and transport
    failures with no HTTP response (connection reset/timeout after dispatch), are
    ambiguous unless non-registration is established authoritatively. Permit automatic
    retries only for recognized, definitive pre-registration errors; apply this to
    clients and intermediary retry policies alike.
- Existing requests that omit `attachments` (or send `attachments: []`) are covered by
  the qualified compatibility guarantee in §1.
- Existing tasks/attempts in the database load `attachments` as an empty array.
- The `attachments` field in responses is always an array (`[]` when empty). Older
  clients can ignore it as an unknown field.
- `TaskSpec.attachments` represents **only the attachments of the initial attempt
  (attempt 1)**. `Attempt` / `SessionAttempt` `attachments` represent that attempt's
  attachments. Follow-ups do not change `TaskSpec` attachments.

Responses (`TaskSpec` / `Attempt` / `SessionAttempt`) include metadata only.

```json
{
  "attachments": [
    {
      "id": "att_...",
      "name": "screenshot.png",
      "media_type": "image/png",
      "size": 123456,
      "sha256": "..."
    }
  ]
}
```

Add a new route to retrieve the content.

- `GET /v1/tasks/{task_id}/attachments/{attachment_id}`
  - Verify that the attachment belongs to the task (and that the ID exists) before
    returning it. An attachment ID from another task returns 404.
  - Revalidate persisted `media_type` against the supported image allowlist before
    constructing `Content-Type`; reject invalid persisted media types with
    `attachment_storage_error` and never emit an arbitrary stored MIME type for inline
    content.
  - `Content-Type: <validated media_type>`
  - `Content-Disposition: inline; filename*=UTF-8''...` (encode the original filename
    per RFC 8187)
  - `X-Content-Type-Options: nosniff`
  - `Cache-Control: private, no-store`
  - Check retention state after validating task ownership and before opening the file,
    synchronized with retention deletion through successful descriptor acquisition, or
    authoritatively revalidate retention state after successful acquisition as well as
    on open failure before serving content. Require an authoritative expiry check after
    successful descriptor acquisition and before serving content; close and reject
    expired descriptors. A retrieval authorized at that point may complete after
    expiration. Do not use the earlier synchronized retention check as a substitute for
    this post-acquisition expiry check.
    For intentionally expired content return e.g. `410 attachment_expired` (including
    deletion-in-progress behavior consistent with the retention state machine); preserve
    `404` for unknown and cross-task IDs regardless of retention state. Reserve
    `attachment_storage_error` and integrity-failure logging for content expected to
    exist. If the metadata exists but expected content is missing or fails the integrity
    check (size/sha256), do not serve it: return a server-side storage error (e.g., 500
    `attachment_storage_error`), log the integrity failure, and distinguish it from an
    unknown or cross-task attachment (404). Distinguish the current upload admission
    limit from the stable maximum supported retrieval size (a hard constant at least as
    large as any allowed upload limit). Validate that persisted `size_bytes` satisfies
    `1 <= size_bytes <= MAX_RETRIEVAL_BYTES` before conversion, allocation, or arithmetic,
    and use overflow-safe arithmetic for the `size_bytes + 1` integrity check; reject
    negative or zero persisted sizes as `attachment_storage_error`. Use the same descriptor-pinned,
    regular-file-only, containment-enforcing safe-open mechanism specified for runner
    delivery, returning `attachment_storage_error` on symlink, FIFO, device, or
    out-of-root violations. Read the file into a bounded buffer up to expected size + 1
    byte, confirm the size equals the expected size and EOF was reached (so appended
    trailing data is detected), verify size and sha256 on that same buffer, and serve
    that verified buffer only after validation succeeds. Do not stream
    before verification or reopen the path after verification. Limit concurrent
    downloads or use an aggregate memory budget covering file reads, verification, and
    response-buffer lifetime, including slow clients. Apply a bounded response-write
    deadline, bounded admission queue or explicit overload rejection, and release
    reservations only after related processing has terminated and buffers are freed
    (not merely when the handler sees disconnect/timeout/error).
  - The assumption that the API has no authentication is unchanged. Do not use ID
    unguessability as a substitute for access control.

#### Why JSON + Base64

It integrates naturally with the existing API, the Web UI's JSON proxy, and the MCP
adapter, and task/attempt creation plus attachment registration can be handled in one
request. It avoids GC and ownership management for unused uploads. Drawbacks are roughly
33% larger transfer size and keeping the entire request in memory.

Alternatives:

| Approach | Pros | Cons |
| --- | --- | --- |
| JSON + Base64 (recommended) | Easy to integrate with existing API/MCP; completes in one request | Larger transfer, memory use; unsuitable for large files |
| multipart | Efficient binary transfer | More implementation across Haskell/Elm/MCP layers and the dev proxy |
| Pre-upload + ID reference | Good for large files, streaming, and reuse | Needs orphan GC, ownership, and task-association state management |

For the v1 size limits, Base64 is sufficient. If requirements exceed the limits, migrate
to pre-upload.

### 3. Storage and Persistence

The API manages the canonical copies.

- Storage root: `HOME_AGENTS_ATTACHMENT_ROOT` (default:
  `<HOME_AGENTS_LOG_ROOT>/attachments`)
- Layout: `<root>/<task_id>/<attempt_id>/<attachment_id>.<ext>`
  - Validate each ID and derived extension as a canonical single path component
    (including during journal replay and cleanup): reject separators, `.`/`..`,
    embedded NULs, and noncanonical representations before filesystem operations, so a
    malformed component cannot cross into another task's directory while remaining
    beneath the root.
  - Separate directories per attempt to support isolation and lifecycle management.
    nspawn mounts only the validated helper-created copy, never the canonical
    directory.
  - Derive the extension from the validated `media_type` (so Pi recognizes the image by
    extension).
  - Never use the original filename.
  - Directories 0700, files 0600. Write to a temporary file, fsync, then publish.
    Require descriptor-relative, containment-enforcing directory traversal and creation
    beneath the trusted attachment root, rejecting symlink components and retaining
    pinned directory descriptors for temporary-file creation, publication, rollback, and
    directory fsync; apply the same rule to cleanup. Prevent destructive publication on
    path collisions: create a fresh attempt directory exclusively and use atomic
    no-replace publication so an ordinary rename cannot replace an existing attachment
    before the journal/DB uniqueness check runs. Require
    distinct attachment IDs within each registration **before publication and journal
    persistence**, independently of atomic no-replace publication (identical IDs with
    different extensions would otherwise produce different filenames and pass publication
    before violating the SQLite primary key). Enforce task-scoped ID uniqueness against
    both committed metadata and outstanding replayable registrations before publication
    and journal persistence (reserve the ID before publication), synchronized with
    concurrent registration and replay. Detect and regenerate collisions before any
    publication; an unexpected post-publication uniqueness violation is an invariant
    failure requiring safe recovery, not an ordinary regeneration path. Attachment IDs
    must not be reused after deletion for the lifetime of the task: persist ID
    persistent ID reservations or tombstones (or equivalent) for the lifetime of the
    task, including for the JSON alternative, so an old retrieval URL cannot resolve to
    a different attachment after retention deletes metadata. Also enforce atomic no-replace
    publication for every file including inside fresh directories. Restrict rollback to
    files demonstrably created by the current registration. Before persisting
    the journal, durably publish all attachment files, including directory entries and
    newly created ancestor directories (fsync each required directory), so a power
    failure cannot leave a durable journal referencing nonexistent files.
- Proposal to add an `attachments` table to SQLite:
  - `task_id`, `attempt_id`, `ordinal`, `attachment_id`, `original_name`, `media_type`,
    `size_bytes`, `sha256`, `created_at`
  - Primary key `(task_id, attachment_id)`, with a uniqueness constraint on
    `(task_id, attempt_id, ordinal)`. Require `task_id`, `attempt_id`, `attachment_id`,
    and `ordinal` to be `NOT NULL` (SQLite permits NULL in composite primary keys and
    treats NULLs as distinct under UNIQUE), require integer nonnegative ordinals and
    verify each registration contains the exact contiguous expected ordinal sequence,
    and require equivalent validation during replay and for the JSON-based alternative.
    Enforce attempt ownership with a composite foreign key `(task_id, attempt_id)`
    referencing a corresponding unique parent key (with SQLite `foreign_keys` enabled on
    every connection) or equivalent transactional ownership validation; align deletion
    behavior with retention and tombstone requirements. Attachment IDs must be unique across all attempts of a task
    (or globally) and enforced by the DB constraint, so retrieval by
    `(task_id, attachment_id)` is unambiguous; handle collisions without overwriting
    existing files.
  - This makes ownership checks, deletion, and consistency checks easier than embedding
    metadata in task/attempt JSON columns. Decide during implementation whether this or
    the existing `resources_json` style fits better, but transactional registration,
    ownership checks, ordering, replay guarantees, and concurrency-safe persistent
    task-scoped uniqueness enforcement are mandatory for either choice; otherwise make
    the normalized table mandatory.
- **Distinguish API-level atomicity from physical storage crash consistency.**
  - Write order:
    1. Validate the entire request (count, size, Base64, magic bytes, structure,
       dimensions).
    2. Atomically reserve byte (root-wide and per-task) and entry-count capacity before
       creating temporary files or directories (including reservations for newly created
       directories where applicable); keep the reservation effective through
       publication, journal persistence, and DB registration, including uncertain
       outcomes and orphan recovery.
    3. Write a temporary file, fsync, and publish each file using the collision-safe
       publication protocol above (atomic no-replace), then fsync every modified parent
       directory and newly created directory level so all file and directory entries
       are durable before journal persistence. Synchronize ancestor-directory creation
       and durability across concurrent registrations, or fsync the entire required
       ancestor chain before journal persistence, so a directory reused from another
       in-flight registration is also durable.
    4. Persist the existing pending journal including attachment metadata and make it
       durable before DB registration. Journal publication and replay must share
       synchronization through confirmed journal durability, or replay must establish
       durability independently before DB registration, so replay cannot observe a
       renamed-but-not-yet-fsynced journal and start a runner prematurely. Both live
       registration and replay must also share an exclusive per-attempt execution claim
       (or equivalent idempotent startup protocol), including recovery from an ambiguous
       startup outcome, so only one execution starts. Synchronize this execution
       claim/startup protocol with intentional deletion: deletion must invalidate any
       unconsumed launch authorization or wait for startup reconciliation and enforce
       the active-execution deletion policy.
    5. Register attachment rows in the same transaction as the task/attempt DB
       registration.
    6. Start the runner only after the DB commit succeeds (never before commit).
  - Before intentional attachment deletion, durably retire or supersede every
    applicable replayable journal before removing authoritative registration state, or
    persist a durable deletion marker that replay honors, so stale-journal replay cannot
    resurrect the registration, its attachment references, or deleted metadata, and
    cannot misclassify legitimate deletion as a conflict. Make metadata deletion (or a durable tombstone
    that also governs DB recovery and execution eligibility) durable before physical
    file removal, including orphan GC acting on recently deleted rows. Intentional
    deletion must synchronize with in-flight replay and initial registration, or both
    initial registration and replay must check the durable tombstone atomically within
    their respective registration transactions (including execution eligibility), so an
    operation already in progress cannot restore metadata or eligibility after deletion
    commits.
  - Do not retire the last replayable journal until the SQLite commit is durable under
    the supported crash model. If the existing journal protocol already guarantees
    this, reference that guarantee explicitly and verify the SQLite synchronization
    settings. Journal retirement must itself be durable before reconciliation or GC
    treats a journal as permanently absent: unlink/rename plus fsync of all affected
    parent directories. If synchronization fails, retain potentially referenced files
    and their capacity reservations until reconciliation establishes a safe outcome.
  - **Journal persistence is the boundary for file ownership and deletability.**
    - Delete created files immediately only when journal non-persistence is established
      (e.g., validation failure or temporary file write failure before journal write).
    - After journal persistence, do not immediately delete files belonging to that
      registration. The same applies when journal persistence itself has an uncertain
      outcome (e.g., an I/O error after rename): retain the files until reconciliation
      determines ownership. Do not delete them when the DB commit outcome is unknown
      either.
    - If the journal was persisted but the DB commit failed, the registration may be
      restored by journal replay on restart, so keep the files as part of a recoverable
      registration. Delete them only after replay confirms they are unnecessary.
  - Due to abnormal process termination or similar, states can remain where only files
    exist after rename and before DB commit, or only DB rows exist. Check consistency
    after startup pending-journal replay and in the cleanup command.
  - Orphan GC must include the DB and **all replayable pending and recovery journals**
    in its reference set. A grace period alone is insufficient. GC must synchronize with
    active registrations or use an explicit in-flight reservation mechanism (including
    across processes if cleanup runs separately) so it cannot delete files being
    registered right after rename. Synchronization must also cover journal replay and
    reconciliation and journal retirement: GC must use a consistent reference snapshot
    so it cannot read the DB before replay commits and inspect journals after replay
    removes them. If either reference source cannot be inspected completely (DB or
    journal) or a consistent snapshot cannot be established, fail closed: retain
    potentially referenced files and their capacity reservations. Account for uncertain
    journal publication or retirement across process restarts: after a failed directory
    fsync, a journal may be absent from the current listing but reappear after a crash.
    Require reconciliation to establish durable journal-directory state before releasing
    uncertain reservations or deleting potentially referenced files, including after a
    process-only restart. Hold synchronization
    continuously from the final eligibility recheck through the actual unlink, or
    atomically claim the file for deletion under synchronization so registration and
    replay cannot reference it until deletion completes or the claim is safely reverted;
    a recheck that releases synchronization before unlink is insufficient.
  - Order startup as replay → integrity verification → execution eligibility, so a
    corrupted attachment cannot reach a runner before the attempt is marked failed.
    Distinguish intentional expiration from corruption: verify only attachments whose
    content is expected to exist under the retention state machine, reconcile
    interrupted deletion first, and never execute an attempt that requires an
    unavailable attachment. If an expected attachment file is missing at startup, or its
    size/sha256 does not match the metadata, do not continue running without the
    attachment; fail the affected attempt
    explicitly (`StartupError` and a log entry) if the failure is detected before
    execution begins. For already-started attempts, follow the existing runtime/recovery
    failure contract and preserve completed results. Because follow-up HTTP requests
    start asynchronously, the failure is observed in the attempt state and logs. A
    consistency scan that discovers corruption in a previously completed attempt must
    report the integrity failure without retroactively changing its execution result.
- **Maintain the existing pending journal / recovery journal contract for registrations
  with attachments.**
  - When the DB commit outcome is unknown after journal persistence, the API response
    follows the existing `withMetadataPendingInsert` / `withMetadata` behavior (success
    if reconcile confirms the registration; otherwise an error. On error, the journal may
    remain and the registration may be recovered by replay on restart).
  - Clients must not assume they can unconditionally retry after an error or transport
    failure. Retrying may duplicate the task or message. Absence from current API state
    is not evidence that a retry is safe because an unreplayed journal may still restore
    the registration; require reconciliation before retrying, or acknowledge the
    remaining duplication risk if reconciliation cannot be confirmed. v1 does not
    introduce a new idempotency key mechanism.
  - Replay must be idempotent regardless of the eventual SQLite representation:
    replaying an already committed registration must not duplicate attachment rows,
    reorder attachments, or silently overwrite conflicting metadata. Register attachment
    rows in the same transaction as the task/attempt DB registration, record the complete
    Task including attachment metadata in the journal, and make replay upserts idempotent.
    Replaying a stale journal must preserve newer committed task/attempt state and
    registrations; validate existing attachment metadata rather than overwrite it, and
    fail safely on conflicting registrations. Recognize an already-committed
    registration only when all immutable registration inputs match the journal (task/
    attempt identity, complete ordered attachment metadata, and submitted prompt or a
    canonical fingerprint covering them), while preserving newer mutable execution
    state; on mismatch, fail reconciliation explicitly, preserve potentially referenced
    files, and prevent execution until resolved. Do not use unconditional `INSERT OR
    IGNORE` or replacement semantics.
  - The execution state and runner startup of attempts restored by replay follow the
    existing startup reconciliation (`reconcileStartup`, `reconcilePendingResumesWith`,
    and non-automatic dispatch of queued attempts). Attempts with attachments are not
    restarted automatically either.

### 4. Passing Attachments to Pi

Pi is assumed to accept multiple `@path` arguments in the form
`pi [options] [--] [@files...] [messages...]` and include text files or images in the
first prompt, but **whether multiple `@file` arguments are actually treated as image
blocks must be verified before implementation** (for both fresh starts and resumes).
Acceptance criteria: inspect the actual provider request and confirm the expected number
of image content blocks, in order, with the correct media types, for multiple images and
mixed supported formats. For missing, unreadable, or readable-but-invalid attachments
(Pi cannot decode or transform them), verify that both fresh starts and resumes cause an
explicit execution failure before provider transmission whenever an attachment cannot
be read, decoded, or transformed (never send an incomplete provider request); if Pi
cannot guarantee this, require an alternative delivery mechanism or keep the feature
disabled. Verify that failed delivery leaves no partial or duplicate user turn eligible
for a subsequent resume; session recovery/quarantine is only a fallback for preventing
reuse of partial or duplicate persisted turns. Test a failed multi-image
submission followed by a successful resume, inspecting both persisted history and the
resulting provider request. Verify that
user-controlled prompt text beginning with `@` or `-` cannot be interpreted as a file
reference or CLI option, including on resume (`--` may stop option parsing without
disabling Pi's `@file` expansion); require a literal-text delivery mechanism if
necessary. Only the trusted generated prompt file and validated attachment paths may
produce file-derived content, and only validated attachments may produce image blocks.
For both fresh starts and resumes, verify that the **new user turn** contains the complete
submitted prompt exactly once and the submitted images exactly once, in order, with the
expected media types and distinguishable image content; use distinguishable test images
(including multiple images of the same format and repeated identical images) and verify
that each provider content block corresponds to the intended source image by position
in submission order, using decoded image comparison or recognizable test markers when
Pi resizes or re-encodes rather than requiring byte-for-byte equality. Apply this to
fresh starts and resumes, distinguishing newly submitted images from historical session
content, but require each provider block's declared media type to match its actual
encoded content and any format conversion to be an explicitly accepted, documented Pi
transformation. Account for
documented Pi image transformations, but require exact preservation of the submitted
prompt, including whitespace and escaping, without Pi-generated file wrappers or other
added text. If `@<promptFile>` cannot preserve these semantics, require an alternative
delivery mechanism or keep the feature disabled. Test multiline prompts and prompts
beginning with `@` or `-`. On resume,
inspect the newly submitted user turn separately from historical messages so historical
images are not mistaken for newly submitted attachments. Successful CLI execution alone
is insufficient; keep the feature disabled if combined text-and-image delivery cannot
be established.

In addition to the prompt file `@<promptFile>`, home-agents lists that attempt's
attachments as `@<attachment path>` arguments.

- Order: list attachments after `@<promptFile>` (verify how Pi presents them during
  implementation).
- Pass attachment paths as absolute paths (same as the existing `@/sessions/<prompt>`).
- Do not embed content in the prompt string.
- Do not include original filenames in the generated prompt in v1: even bounded and
  escaped printable filenames can carry instructions directed at the model. Do not
  inject generated attachment IDs or ordinal labels into the user turn either in v1
  (the submitted prompt must be preserved exactly); permit generated identifiers only
  in internal metadata and filesystem paths. Verify that Pi's automatic `@file`
  expansion exposes only generated filenames, not original client-supplied names, and
  does not inject identifiers into the provider-visible prompt. Avoid interpolating
  original filenames into CLI arguments or filesystem paths.

#### Local Runner

- Pass the absolute path saved by the API directly as `@<path>` only when
  synchronization protects the verified content through Pi's actual read under the
  stated trust model; otherwise deliver through a protected object's path.
- The local runner runs under the same UID as the API, so it can read the file.
- No additional mounts or copies are needed when direct canonical-path delivery is
  protected as above. If Pi provides no reliable read-completion signal, retain
  protection until process termination. Protection must survive API restart while Pi is
  still running: use restart-safe protection or reconcile surviving runner processes
  before retention, replacement, or orphan cleanup resumes, or require a protected
  immutable staging object whose lifetime is independent of the API process.
- Before startup, the local runner must verify each attachment's file type, size, and
  sha256 and fail explicitly on missing or corrupt files. Use non-operational metadata
  inspection (`O_PATH`/equivalent) and perform the verification read on the same
  inspected regular-file object via a pinned descriptor or equivalent safe-open
  mechanism; reject symlinks and enforce containment beneath the canonical attachment
  root. Validate persisted `size_bytes` against the stable supported retrieval maximum
  (not the current upload admission limit) before allocation, arithmetic, or reading,
  using checked arithmetic for the extra byte. Bound the verification read: hash at most
  expected size + 1 byte and reject premature EOF, excess bytes, or digest mismatch, so
  concurrent appends by a same-UID process cannot make hashing unbounded. This FIFO/device safety guarantee applies only
  to the runner's verification operation; substitution before Pi's subsequent reopen can
  still cause blocking or device activation under the documented same-UID trust model.
  Require the verified content to remain immutable and accessible through Pi's actual
  read via a pinned immutable object, protected staging, or equivalent synchronization
  with replacement, in-place mutation, and retention deletion; scope this guarantee to
  cooperative application operations including retention deletion, or require protected
  immutable staging that resists same-UID mutation. A pinned descriptor alone does not
  prevent in-place modification. Document the residual pathname-reopen risk if Pi must
  reopen by pathname.
- The local runner limits only the arguments passed to Pi; it does **not** provide
  filesystem access isolation. Pi's file tools can still read, modify, replace, or
  delete other attempts' attachments and the canonical attachment store under the same
  UID. Disabling attachment delivery for the local runner does not prevent that access.
  Document this confidentiality, integrity, and availability risk alongside the residual
  TOCTOU risk. If filesystem isolation or canonical-store integrity must be protected
  from runner actions, require a sandbox or separate execution identity with no access
  to the canonical attachment store, or prohibit local-runner execution entirely while
  that store is accessible.

#### nspawn Runner

The helper owns a root-owned 0700 area that the API cannot write to. Also, the helper
socket protocol has a 64 KiB limit per request, so do not send image bytes to the helper.

- Pass only attachment **metadata** to the helper (`attachment_id`, `attempt_id`,
  `media_type`, size, sha256). Do not pass arbitrary host paths from the API.
- Starting from the configured API attachment root, the helper derives the source path
  from validated `task_id` / `attempt_id` / `attachment_id`. Validate IDs with strict
  formats (like existing task/attempt IDs), and derive the extension from the helper's
  own allowlist.
- **To avoid TOCTOU, the helper starts from a trusted root directory FD and walks every
  path component with `openat2` (`RESOLVE_BENEATH | RESOLVE_NO_SYMLINKS |
  RESOLVE_NO_XDEV`) or equivalent protection.** Reject symlinks, resolution outside the
  directory, non-regular files, and unexpected link counts unconditionally. Reject
  mount crossings beneath the root unconditionally (`RESOLVE_NO_XDEV` or equivalent);
  v1 does not permit reachable nested mounts. Open source
  files with a non-operational metadata open (`O_PATH` or equivalent), verify that the
  object is a regular file, then obtain a readable FD bound to that same verified object
  without re-resolving the untrusted pathname. If using the trusted `nodev` source
  filesystem fallback, still require `RESOLVE_NO_XDEV` or equivalent mount-crossing
  prevention, require `O_NONBLOCK` when directly opening an unverified source, followed
  by `fstat` and regular-file validation before reading. `O_NONBLOCK` alone does not
  prevent device-open side effects. From the same opened
  FD, verify ownership and size while copying with a size limit, and verify the sha256
  of the copied bytes. Copy exactly the declared size, check EOF with a bounded one-byte
  probe, and reject premature EOF or excess data before publication; never write the
  probe byte to the destination or exceed reserved capacity. Require the source regular
  file to be owned by the configured
  API storage UID independently of request metadata: verify ownership and link count on
  the metadata FD before reopening for reading, and recheck on the readable FD before
  copying. The `nodev` fallback must perform these checks immediately after `fstat`
  before reading any bytes. Reject unexpected ownership even when supplied size and hash
  match. The hash sent by the API is used for consistency checking, not as a trust
  boundary.
- Harden the privileged helper independently of the API: enforce attachment count,
  per-file and aggregate size limits, unique attachment IDs, and consistency with the
  enclosing task/attempt. Use safe, exclusive destination creation, publish the complete
  verified set atomically, and clean up on failure. Enforce helper-side storage
  exhaustion protection with atomic byte and entry-count reservations covering staging,
  published, and orphaned copies, or an equivalent enforced filesystem quota with
  explicit exhaustion handling; API canonical-store quotas alone do not protect the
  helper filesystem. Also bound durable manifests, launch intents, and completion
  records with a safe retention policy: garbage collection must not make a previously
  executed attempt eligible for relaunch, and if authoritative evidence has expired,
  reject stale launch requests rather than treating missing evidence as proof that
  execution never began. Require a concrete freshness mechanism independent of
  garbage-collected records, such as trusted bounded-lifetime launch authorizations with
  execution evidence retained through their entire validity period, or an authoritative
  persistent replay watermark; fail closed when freshness cannot be established. Make
  authorization expiry immutable per attempt, or have an authoritative issuer durably
  prevent reauthorization of previously executed attempts; evidence retention must cover
  all authorizations that could permit execution of that attempt. Use a trusted
  non-regressing time source or durable expiry watermark and fail closed when time
  validity is uncertain (e.g., clock rollback across helper restart). Freshness
  validation, replay-evidence lookup, and durable launch-intent acquisition must be
  atomic with respect to evidence GC, or freshness must be revalidated within the
  synchronized acquisition operation.
- The copy destination is a helper-owned **per-attempt** directory (e.g.,
  `<helperRoot>/attachments/<task_id>/<attempt_id>/`), with ownership set according to
  the existing uid shift. Keep published directories, files, and relevant ancestors
  protected from modification by the runner and API throughout verification, mounting,
  and execution; grant the shifted runner UID only traverse/read access and prohibit
  writable aliases accessible to it. Apply the same invariant to recovery and reuse.
  Publish only after verification succeeds, and bind-mount only that attempt's directory
  read-only at `/attachments` in the container. Past attempts' attachment files are not
  visible in the container through this mount; this filesystem isolation does not remove
  images retained in Pi session history.
- Define helper copy recovery: if the helper crashes after publication but before runner
  startup or acknowledgement, a retry that finds an existing per-attempt destination
  must validate filesystem identity, not just manifest contents: descriptor-relative,
  no-symlink traversal; verify directory/file ownership, type, link count, permissions,
  exact membership, and hashes against the durable manifest, then bind-mount the
  verified directory without a pathname substitution race. Extend the initial copy's
  non-operational open, mount-crossing prohibition, and bounded hashing to recovery,
  rejecting oversized, growing, non-regular, or mount-substituted entries before reuse.
  Reuse an identical complete set or fail explicitly on mismatch. Before
  retrying startup, reconcile any existing runner/container by the composite
  `(task_id, attempt_id)` identity (or enforce global attempt-ID uniqueness); reuse an
  existing execution or fail explicitly if its state cannot be determined, so a lost
  acknowledgement cannot cause duplicate execution. The helper must require each
  attachment's `attempt_id` to equal the enclosing launch request's attempt ID and
  derive source paths from the validated enclosing task and attempt IDs; reject
  mismatched, otherwise valid IDs. The authoritative execution record
  must bind `(task_id, attempt_id)` to the complete immutable execution identity
  (attachment manifest plus execution-parameter digest: prompt, session, execution
  configuration, or a canonical digest covering them) durably before or atomically with
  publication, independently of launch intent. Reject conflicting retries (including
  changed-prompt/changed-session with unchanged manifest) before reuse or startup, even
  if the published directory has already been removed. Require an exclusive, durable,
  per-attempt launch-intent acquisition serializing competing requests, including across
  helper processes and restarts; a losing request must reconcile the existing intent
  rather than launch independently. Serialize reconciliation and
  startup per attempt, including across helper processes, or use an equivalent atomic
  runner identity mechanism, so two concurrent retries cannot both start a runner.
  Require durable attempt-scoped startup/completion evidence or an equivalent
  authoritative execution record. Bind the immutable manifest durably to the attempt
  **before or atomically with publication**, independently of launch intent, and reject
  missing or conflicting manifest evidence during recovery rather than reconstructing
  ordering from directory contents. Persist a durable, manifest-bound launch-intent
  record **before the first startup side effect**. If prior execution cannot be ruled out
  (including when the container has disappeared or a runner exits before reconciliation),
  fail explicitly rather than treating container absence as permission to restart;
  automatic relaunch is allowed only when authoritative evidence establishes that
  execution never began. Never overwrite an active mount.
  Include abandoned staging directories in recovery cleanup, with synchronization
  against active publication and cleanup operations (including across helper processes
  if applicable) so recovery cannot delete an in-progress staging directory or a mounted
  destination. Extend this attempt-scoped exclusion or durable pin across publication,
  reuse verification, startup, mount establishment, and cleanup so cleanup cannot race
  with startup immediately before mount establishment.
- Pass `@/attachments/<attachment_id>.<ext>` to Pi.
- On session resume, resolve the uid mapping and ensure the resumed attempt's newly
  published directory and files are readable under that mapping before mounting. Do not
  recursively change ownership of historical copies or active mounts. Place new
  attachments for the resumed attempt through the same path.
- Helper request size: distinguish two checks. Before enablement, verify the protocol
  can accommodate the supported prompt and attachment limits, resolving the 128 KiB
  prompt limit vs the current 64 KiB helper limit mismatch without reducing the existing
  prompt limit (or document explicitly if the prompt travels separately). Before
  registration, validate the actual serialized helper request—including JSON escaping,
  prompt, attachment metadata, and protocol framing—or a conservative upper bound for
  that specific request against the **effective, agreed helper protocol limit**; a
  global worst-case calculation must not reject otherwise valid small requests. Both
  API and helper must enforce the same effective limit consistently (64 KiB is the
  current limit, not an unconditional post-resolution requirement). Include attachment
  metadata in `nspawnPromptFits`; if it does not fit, reject explicitly (e.g., 400
  `helper_request_too_large`).
- Add the helper's copy-source root as a configuration value (e.g.,
  `HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT`). Keep it consistent with the API-side
  root.

#### When the Model Does Not Support Image Input

- When incompatibility is known or image capability is unverified, **reject attachments
  before registration** (e.g., 400 based on API configuration/model allowlist). Pin the
  verified effective model to the attempt or revalidate the actual model immediately
  before execution (including recovery, resume, and provider fallback); prevent runtime
  fallback to an unsupported or unverified model when images would be sent. Check the
  effective model on resume as well. Enforce capability before every image-bearing
  provider request, including tool-result continuations and model fallback; if Pi
  cannot guarantee this, disable image-producing tool paths for incompatible models or
  fail the attempt before transmission. Apply the same fail-closed rule to both unsupported
  and unverified effective models for text-only follow-ups that resume an image-bearing
  session (including after attachment enablement is disabled): if the effective model
  may not consume historical images that Pi would resend, reject or fail explicitly
  rather than silently discarding historical image blocks. Disabling new attachments
  does not necessarily prevent historical images from being sent to the provider.
  Historical-image capability checks need durable session-level evidence: attachment
  metadata or canonical files may be deleted while Pi retains image blocks in session
  history. Require a durable indication that the session may contain historical images
  (independent of attachment retention and feature enablement), persisted **before Pi
  can receive images** (including during recovery), and retained until authoritative
  history establishes images are absent or the session is permanently deleted;
  conservative false positives are acceptable. Clear the marker only when history is
  image-free and no pending or recovering attempt can introduce historical images;
  coordinate marker updates, pending image delivery, authoritative history inspection,
  and resume capability checks with session-scoped synchronization or generation-based
  coordination. Cover non-attachment image sources too: images introduced through Pi
  tools (e.g., reading an image file) and pre-existing sessions created before marker
  support. Require verified coverage of every image-producing path, or authoritative
  history inspection for sessions without trustworthy marker coverage; treat legacy and
  otherwise untracked sessions as unknown, not image-free. Alternatively inspect
  authoritative Pi history before resume under the same session-scoped synchronization
  or generation-based protocol covering history inspection, pending/recovering image
  delivery, and resume authorization; if historical image presence cannot be
  determined, fail closed for unsupported or unverified models.
- Reserve `StartupError` for capability mismatches detected during startup or recovery
  **before execution begins**. In that case, do not run without the images; terminate
  the attempt explicitly with `StartupError`. Failures after execution begins follow the
  existing runtime failure contract. Retention, deletion, and capacity accounting for
  already accepted attachments follow the normal rules.
- **Silently dropping images and succeeding the task is not allowed in either case.**
- Do not enable the attachment feature itself in configurations where image input
  delivery cannot be verified.

As an alternative, the API could send Base64 to the helper and have the helper write the
files, but that would require enlarging the socket line buffer and memory limits and would
bloat requests with prompts plus images, so it is not adopted.

### 5. Web UI

- Add file selection, clipboard image paste, and if possible drag-and-drop to the
  composer (both new task and follow-up).
- Specify the Elm/JavaScript data flow: keep `File` objects and preview object URLs in
  JavaScript and expose opaque handles plus metadata to Elm; do not keep Base64 in the
  Elm model. Use JavaScript-owned submission for attachment-bearing requests: Elm passes
  metadata and opaque handles, JavaScript constructs and submits the final request, and
  Elm receives submission-ID-correlated results. This avoids transferring large Base64
  strings through Elm ports. Encode to Base64 only at submission, strip the `data:` URL
  prefix, revoke object URLs when no longer needed, and define cancellation, failed-send,
  and stale asynchronous callback handling. Bind asynchronous encoding results to a
  submission ID and an immutable snapshot of the entire logical request (destination
  task, prompt, options, and ordered attachment identities) before the first
  asynchronous operation so stale callbacks cannot attach images to a different message
  or task; construct the request exclusively from that snapshot. Either disable composer
  mutations until dispatch or isolate subsequent edits as a new draft; successful
  submission clears only the submitted snapshot, never newer edits. Preserve existing idempotency semantics: distinguish an
  unknown submission outcome from a definitive rejection, avoid automatic retries, and
  require reconciliation before resubmission. Use a shared in-flight submission guard
  per composer, acquired before encoding or dispatching either the text-only or
  attachment-bearing path. Preserve the guard for unknown outcomes until reconciliation,
  and ensure stale callbacks cannot clear a newer submission's guard. Persist the
  unresolved submission identity and guard before dispatch, not only after an unknown
  outcome is observed; if persistence fails, abort before dispatch so reload/crash
  between dispatch and response handling cannot lose the guard. Define a stable logical
  composer identity across tabs and require atomic guard acquisition and ownership-checked
  release through a shared transactional mechanism (e.g., IndexedDB) or equivalent
  server-side deduplication; a read-then-write localStorage check is insufficient.
  Acquire/persist the guard and unresolved submission identity in one transaction and
  await its `complete` event before dispatch; abort submission on transaction failure or
  abort, and use strict durability where browser/OS crash durability is required.
  Ownership verification, guard release, and unresolved-record removal must also be one
  transaction conditional on the matching submission ID for all definitive outcomes and
  completed reconciliation. Scope
  this client-side guarantee to intact shared storage; where duplicate prevention must
  survive storage eviction/clearing, require server-side deduplication or authoritative
  reconciliation.
  Recheck ownership and cancellation after asynchronous encoding and immediately before
  dispatch so a paused tab cannot dispatch a stale submission after another tab
  completes recovery; account for the remaining race between the final check and
  network dispatch in the recovery flow (client-side guards alone cannot guarantee
  exactly-once registration). When
  server-side reconciliation is unavailable, require an authoritative reconciliation
  mechanism or an explicit user-mediated recovery flow explaining the duplicate-submission
  risk; a crash after guard persistence but before dispatch is locally indistinguishable
  from a crash after successful registration, so elapsed time or a single negative
  lookup cannot establish non-registration while an earlier request might still commit.
  Fail closed before dispatch: resolve every selected handle and successfully encode
  every file; missing, expired, mismatched, or unreadable handles and encoding failures
  must abort the whole submission with a visible error, never fall back to text-only or
  send a subset. Treat these pre-dispatch failures as definitive local failures, not
  unknown server outcomes. On definitive pre-dispatch failure or cancellation known to
  precede dispatch, release the guard with an ownership check and remove the unresolved
  submission record; if cleanup fails, retain a recoverable state rather than
  permanently blocking the composer. Cancellation or network abort after dispatch is an
  unknown outcome unless authoritative evidence establishes non-registration (aborting
  `fetch` does not prevent the server from committing). Clean up guard and unresolved
  record transactionally, conditioned on submission ID (or use a single combined
  record), for definitive responses, local failures, cancellation known to precede
  dispatch, and recovery so a stale callback cannot delete a newer submission's record.
  Retain both records for indeterminate post-dispatch cancellations until reconciliation
  or explicit user-mediated recovery. Define how
  unresolved submissions retain their identity and reconciliation state across composer
  recreation (navigation, remount, page reload), using server-side reconciliation where
  available; do not persist raw images or Base64 merely to preserve the guard.
- Validate count, per-file size, aggregate size, and supported type on the client
  before reading files into memory for Base64 encoding (never only after encoding);
  oversized selections must fail without invoking the encoder or dispatching a request.
  Display attachment chips (name, size, thumbnail, remove button). Before creating decoded previews, apply
  bounded dimension/pixel checks or omit previews when dimensions cannot be safely
  established. If animated formats are accepted or animation cannot be reliably excluded
  before browser decoding, require bounded frame count and aggregate decoded pixels, a
  safe static thumbnail, or no preview. Apply these limits to both composer previews and
  history thumbnails. Bound concurrent preview decoding and release preview resources
  on removal, cancellation, and composer disposal.
- On send, JavaScript-owned submission includes `attachments`; reserve the existing Elm
  `encodeTaskRequest` / `sendInstruction` encoders for attachment-free requests.
- In the conversation view, render thumbnails/links from attempt attachment metadata,
  referencing `GET /v1/tasks/{id}/attachments/{attachment_id}` for images. Do not keep
  Base64 in the Elm model. Bound history rendering resources: lazy-load images, limit
  concurrent fetches/decodes, release off-screen image resources, or show links only.
- `web/dev-server.mjs`:
  - Raise the body limit for task-create and message POSTs to 16 MiB (only those routes).
  - Both alternatives must reject non-identity `Content-Encoding` before admission,
    buffering, parsing, or forwarding; remove any header-preservation exception. Test
    direct and proxied requests for equivalent rejection and zero registrations.
  - Choose explicitly between two alternatives: (a) retain the existing whole-body
    UTF-8/JSON validation with bounded admission control before buffering at the proxy,
    enforcing JSON nesting depth and token/container limits, duplicate-key detection,
    unpaired-surrogate rejection, and lexical validation equivalent to the API before
    constructing an unrestricted tree, and forwarding the original unmodified body bytes
    after validation (never parse and reserialize, which could erase duplicate keys,
    normalize escaped Base64, or change non-attachment byte accounting), or (b) use
    bounded streaming, enforce the wire-size limit incrementally, propagate cancellation,
    and delegate attachment-specific validation to the API while preserving original
    bytes; proxy and API must not diverge due to parser-specific normalization. Both alternatives must reject non-identity `Content-Encoding` before
    reading/forwarding the body; do not preserve the header for API enforcement.
    Direct and proxied requests must have equivalent rejection behavior. Base64 encoding
    does not resolve the buffering issue. In both alternatives, apply bounded read
    deadlines,
    overload rejection or bounded queuing, and release resources on timeout, disconnect,
    cancellation, and error so slow clients cannot exhaust proxy capacity.
  - Add the attachment GET route to the proxy targets and stream binary responses with
    backpressure, write deadlines, a concurrent-connection limit, and upstream
    cancellation when the client disconnects.
  - For both buffered and streaming POSTs, classify proxy-generated `502`/`504`,
    timeout, or disconnect after forwarding as indeterminate whenever registration
    cannot be ruled out, never as definitive rejection; retain the submission guard and
    unresolved record, and apply bounded upstream response deadlines. Also bound
    downstream response buffering, apply backpressure and write deadlines for both POST
    alternatives, and release resources on timeout while preserving indeterminate-
    submission handling when registration may already have occurred.
  - For streaming POSTs, the API must not begin registration until the entire body is
    received and validated. The proxy must withhold upstream request completion until
    downstream EOF and successful wire-size validation; never forward a truncated body
    as a complete request, and ensure HTTP framing cannot make the API observe premature
    completion. Aborting upstream after discovering an oversized body is insufficient if
    the API already received what it considers complete. A wire-size rejection generated
    by the trusted proxy before upstream request completion, or by the API before
    registration, guarantees zero registrations. Clients must still apply the
    authoritative error-code and retry rules in §2; HTTP 413 alone is not proof of
    non-registration.

### 6. MCP Adapter

- Add an optional `attachments` field to the input schemas for `start_task` and
  `send_message`, and forward it to the API as-is. Validate strictly before any lossy
  normalization: JSON-RPC parsing, schema coercion, or serialization must not discard
  duplicate keys, unknown fields, or malformed attachment values, and invalid
  attachments must never be silently dropped. Validate the original attachment Base64
  token against the API's lexical rules before decoding or reserialization (so escaped
  Base64 cannot bypass API rejection). Define which wire-level constraints apply to the
  MCP envelope versus the serialized HTTP request.
- Enforce the API constraints as upper bounds; the adapter may impose stricter
  transport-specific limits.
- **Practicality note**: having a model generate or transcribe several MiB of Base64 as
  tool arguments may be impractical in terms of context length, output tokens, and cost.
  Check whether the MCP client can inject images into arguments programmatically; if
  not, defer MCP attachment support in v1 (let the API / Web UI go first). When MCP
  attachment support is unavailable/deferred, both `start_task` and `send_message` must
  explicitly reject attachment-bearing requests before schema stripping or argument
  normalization, with no API submission.
- Verify MCP transport limits, not just the schema: confirm that JSON-RPC framing, the
  input reader, and any configured message-size limits accommodate the maximum
  **advertised MCP-supported request**, including JSON-RPC overhead. Deterministically
  reject requests exceeding that limit before forwarding. Define bounded rejection of oversized
  inputs and bounded buffering plus in-flight admission/backpressure before parsing and
  forwarding large messages, accounting for JSON-RPC parsing and HTTP serialization
  copies. Bound MCP JSON parsing resources too: enforce nesting depth, token count, and
  container cardinality during MCP envelope parsing before constructing an unrestricted
  JSON tree, consistent with the HTTP proxy requirements. Detect duplicate JSON object
  keys, including escaped-equivalent keys, during MCP parsing before constructing the
  tree so ambiguous attachment input cannot be normalized before forwarding. Require
  strict UTF-8 decoding and reject unpaired JSON surrogate escapes before normalization,
  consistent with API validation. Bound envelope fields, request IDs, object keys, and
  tool arguments; incrementally skip unneeded string values without materializing them
  and fail closed on over-limit fields. Require transport-appropriate read deadlines,
  cancellation propagation, and resource release on disconnect, timeout, and error;
  preserve the unknown-registration outcome when cancellation occurs after API dispatch.
  Bound outbound JSON-RPC response queues/writes too, with write deadlines and
  backpressure or session termination when the output limit is reached; preserve
  indeterminate registration semantics if delivery fails after API dispatch.
  Test both tools end-to-end
  with representative near-limit payloads, concurrent near-limit requests, deeply
  nested payloads, and high-cardinality payloads.
- If the MCP transport cannot accommodate the API limits, impose stricter MCP-specific
  limits, defer MCP attachment support, or consider a separate pre-upload approach for
  MCP. MCP limitations must not block the HTTP API / Web UI release. When MCP
  attachments are unsupported, reject them in the input schema or with an explicit
  error; never silently discard them.
- Check the adapter's log output so Base64 does not remain in MCP traces or logs.
  Also require bounded, sanitized validation errors and tool error responses that never
  include Base64, raw request bodies, or attachment contents, including errors generated
  by JSON-RPC and schema-validation libraries; test malformed and oversized inputs for
  leakage. Define a bounded, accepted JSON-RPC request-ID grammar; reject invalid IDs
  before dispatch without reflecting their contents. Valid correlation IDs are exempt
  from payload-redaction guarantees only in the response ID field itself, and must still
  be prohibited in logs/traces (test valid and rejected payload-bearing IDs). Preserve request IDs losslessly or
  restrict numeric IDs to safe integers before any lossy conversion, so adjacent
  out-of-range IDs or concurrent requests cannot be miscorrelated. MCP prohibits
  reusing an ID within the same session, not merely while in flight: define bounded
  session-scoped duplicate detection (including session expiration or rotation when
  tracking capacity is exhausted) and reject duplicates before dispatch in a
  protocol-compatible way that does not emit a second response under the same ID or
  disturb the original request's cancellation state/eventual response. Preserve
  duplicate-detection state across restart, reconnect, and instance handoff for as long
  as a session remains valid, with atomic check-and-reserve across all handlers; if that
  state is unavailable or lost, invalidate the session before accepting further
  requests (or limit sessions to process lifetime and invalidate on restart). Reserve
  the ID atomically before emitting any response carrying a valid request ID, including
  validation errors, and retain the reservation for the session even when validation
  fails. Require a valid
  MCP request ID before dispatching either submission tool. Handle missing and explicit
  `null` IDs distinctly: only an otherwise valid JSON-RPC request without an ID is a
  notification (no response, no API submission); a malformed envelope without an ID
  receives the applicable protocol error; explicit `id: null` is not a notification and
  must be rejected with a protocol-compatible invalid-request error. No case may
  dispatch an API submission.
- Propagate `registration_outcome_unknown` and ambiguous post-dispatch transport
  failures as distinguishable, non-automatically-retryable outcomes; do not convert
  them into ordinary retryable tool errors and do not retry internally. Distinguish
  upstream API acknowledgement loss (adapter returns an explicit non-retryable unknown
  outcome) from downstream MCP response loss (client must treat transport failure as
  indeterminate and avoid automatic resubmission); test both cases for both tools.

### 7. Logs, Sessions, and Privacy

- Pi's session JSONL is likely to store Base64 image data. This remains in Pi's session
  area.
- home-agents stores Pi's stdout JSON events as JSONL logs. If image data appears in
  `message_end` or similar events, logs may grow large and the existing
  `maxLogLineChars` line truncation may break events.
  - **Process JSON containing images before line truncation and before persistence.**
    Remove image `data` / replace it with metadata references before truncating at the
    line length limit. Truncate approved field values before serialization, or replace
    oversized serialized events with a valid bounded JSON placeholder, so every persisted
    JSONL line remains parseable JSON. Redaction only when reading already-stored logs is
    insufficient.
  - **Set a separate input limit for the image-removal processing itself.** Do not read
    an unbounded line into memory before JSON parsing; if the image-removal limit (e.g.,
    1 MiB) is exceeded, discard bytes to the newline using constant memory and record
    only a fixed placeholder. Discarding a huge event must still allow subsequent events
    to be processed correctly.
  - Log redaction/truncation must not break the runner's execution-state tracking or
    completion detection. If the runner derives state from the same event stream, handle
    the event separately from log persistence so a discarded log line does not lose
    completion information. Keep the state-tracking path memory-bounded too: extract
    lifecycle fields incrementally from oversized events, or use another authoritative
    completion mechanism. Bound aggregate memory too: use bounded queues and an explicit
    backpressure or discard policy that preserves lifecycle reconciliation and continuous
    stderr draining when stdout/stderr processing or persistence falls behind.
    Incremental extraction must not commit lifecycle transitions
    until the complete event is validated against the expected schema: completion-like
    strings in user-controlled text, nested fields, duplicate lifecycle keys, or
    malformed/truncated JSON must not trigger transitions. Bound JSON parser complexity
    during log processing too: enforce depth and token/container limits during parsing,
    including incremental lifecycle extraction; on violation, fail closed without
    persisting raw content or committing lifecycle transitions. Bound per-token memory:
    incrementally skip irrelevant values without materializing them, bound decoded
    object keys and lifecycle field values, and fail closed on overflow. Also set a
    finite per-event byte or processing-time limit for incremental lifecycle extraction,
    separate from the log-persistence limit; on overflow abandon extraction, continue
    draining in constant memory, and use the authoritative fallback/reconciliation.
    (MCP parsing separately bounds envelope fields, request IDs, object keys, and tool
    arguments; lifecycle-field limits belong to this runner log-processing path.) Define an
    authoritative fallback or bounded reconciliation that produces an explicit failure
    or indeterminate outcome when completion cannot be established (e.g., oversized,
    malformed, or truncated terminal events, including EOF without a newline).
  - Do not rely on image-likeness heuristics for lines that fail parsing, and do not
    record raw data. For invalid JSON, oversized input, or huge input without newlines,
    replace with a fixed placeholder or skip logging. Apply fail-closed logging to every
    persisted event, including recognized event types with unknown fields: use recursive
    allowlisting or equivalent schema validation and log only explicitly approved fields
    or a fixed placeholder, so image payloads in unexpected fields or nested structures
    are not persisted. Recursive allowlisting alone is insufficient for approved
    free-text fields (e.g., tool output, error messages, echoed request text) that can
    contain raw image payloads: define which free-text sources are trusted for
    persistence, and omit or replace untrusted payload-bearing fields with fixed
    placeholders unless their content can be safely sanitized.
  - Apply the same non-persistence of raw image payloads to stderr, exceptions, debug
    logs, API error responses, and MCP adapter logs. Apply input-size bounds to stderr
    too: cap buffering, discard oversized/no-newline output using constant memory, and
    keep draining continuously so the child process is not blocked.
  - Keep redaction active for all Pi event streams regardless of the feature flag or
    whether the current request has attachments: previously accepted attempts can
    continue after disablement, and resumed sessions may emit historical image content.
  - Keep the original in the Pi session as-is.
  - Implement this log removal in the same slice as runner attachment support (do not
    defer it).
- Attempt-scoped filesystem isolation does not imply model-context isolation. Images
  retained in Pi session history may be included in subsequent model requests when a
  session is resumed; verify the actual behavior on resume.
- Deletion removes managed attachment files but does not guarantee removal of copies
  retained in Pi sessions, external MCP client traces, backups, or other independently
  managed storage. home-agents must not persist raw image payloads in its own logs.
- Because the API has no authentication, attachments have the same access authority as
  task information. Maintain the existing assumption that the API is not exposed
  directly to untrusted networks.

### 8. Retention and Deletion

- Delete attachment copies in the nspawn helper area through the same task deletion flow
  as existing workspaces/sessions.
- The API canonical copy (attachment root) lives under the log root by default and is
  outside the existing nspawn retention deletion (which targets the helper root).
  Retention and manual deletion must target the configured
  `HOME_AGENTS_ATTACHMENT_ROOT` regardless of its location; add it to deletion targets
  and align deletion records, auditing, and failure recovery with existing
  ADR-0024–0026. If the configured root changes while managed data exists, require an
  immutable root, a validated migration procedure, or durable root identity sufficient
  for retrieval, recovery, capacity accounting, and deletion across changes.
- Canonical copies are always subject to the same deletion requirements regardless of
  runner. Any unresolved local-runner deletion policy applies only to additional
  runner-specific copies, if such copies exist; resolve that policy before enabling the
  local runner in production.
- Coordinate deletion with registration, journal replay, active execution, queued
  attempts, and active downloads: retention/manual deletion must not race with
  attachment publication, pending journal replay, active runner staging, or a running
  attempt that may still open attachment files asynchronously. Atomically prevent
  already-registered queued attempts from transitioning to execution by cancelling them
  durably or deferring deletion until they reach a terminal state; restart recovery must
  not requeue a deleted attempt. Wait until the attempt has terminated and
  runner-specific mounts or file dependencies are released, or explicitly cancel and
  drain the attempt first. Prevent new downloads once deletion is committed, define
  whether an already-authorized download may finish, and account for storage retained by
  open file descriptors until they close. Serialize deletion with those operations or
  use durable deletion markers consistent with ADR-0024–0026, and test deletion across
  crash/replay, active-execution, and concurrent-download boundaries. If ADR-0024–0026
  already guarantee this, explicitly state that those guarantees extend to attachment
  files and attachment-bearing journal entries.
- Retention deletion and capacity limits are prerequisites for production enablement and
  must not be dropped from the implementation slices.

### 9. Feature Enablement Conditions

- The attachment feature is disabled by default (configuration flag, e.g.,
  `HOME_AGENTS_ATTACHMENTS_ENABLED=false`). When disabled, or when the current runner
  does not support attachments or is not enabled for attachments, reject requests with
  attachments with an explicit error (e.g., 409 `attachments_unavailable`). Distinguish
  runner capability from per-runner enablement: new registrations require both. An
  unsupported or disabled runner must never ignore attachments and run anyway. Define
  separate semantics for the global upload flag and per-runner enablement:
  - Disabling global uploads preserves previously accepted work.
  - Disabling attachment execution on a specific runner prevents queued attachment-bearing
    attempts from starting there and produces `StartupError`, even if the runner remains
    technically capable.
  - Define the cutover for in-flight submissions when uploads are disabled: specify the
    acceptance boundary and synchronize disablement with registration (whether
    pre-disablement admissions are grandfathered or must revalidate the flag before
    durable acceptance). Rejected submissions release reservations without discarding
    replayable registrations. Test disablement during upload, after reservation, and
    immediately before/after durable journal publication, including restart recovery.
  - Define the authoritative transition to running and synchronize it with per-runner
    disablement so check-then-launch cannot start an attempt on a newly disabled runner;
    synchronize the startup authorization boundary with disablement including ambiguous
    startup reconciliation and restart recovery; specify recovery semantics for attempts
    interrupted during that transition, and test disablement between authorization and
    launch (distinguishing already-authorized executions from queued attempts that must
    receive `StartupError`), including restart recovery and historical-image resumes.
  - Define the registration cutover for per-runner capability/enablement changes:
    specify whether a submission that passes runner checks before disablement or
    capability loss may register afterward, and synchronize those checks with the
    registration boundary or explicitly grandfather earlier admissions while retaining
    mandatory startup checks. Test both changes between reservation and durable
    publication, including restart recovery.
  - Per-runner disablement applies to attachment execution including historical images:
    reject new starts and resumes that may transmit historical images on a disabled
    runner, while grandfathering already-running attempts until termination. Require
    both runner capability and enablement at registration, startup, and resume checks
    whenever historical images may be transmitted, independently of model capability
    and the global upload flag. Keep global upload disablement independent; test both
    policies independently after restart, test disablement during a multi-turn attempt
    followed by a subsequent resume, and test runner capability loss between
    registration and resume including restart recovery.
  - Running attempts continue unchanged.
  Test both configuration changes independently between registration and startup,
  including restart recovery.
- Define behavior when the flag is disabled after attachments already exist:
  - Reconcile attachment-bearing registrations interrupted before disablement: distinguish
    durably accepted registrations from incomplete submissions, preserve accepted work
    and its files, and reclaim abandoned reservations without bypassing the disabled flag
    for new submissions.
  - Retrieval of stored attachments remains available; do not serve corrupted content.
  - Running attempts continue. Queued attempts with attachments may still run if their
    runner both supports and is enabled for attachments; otherwise they fail explicitly
    (e.g., `StartupError`) rather than running without their attachments.
  - Text-only follow-ups resuming image-bearing sessions still require an effective
    model that can consume historical images Pi may resend; reject or fail explicitly if
    not. Disabling new attachments does not necessarily prevent historical images from
    being sent to the provider.
  - Retention, deletion, capacity accounting, and orphan GC continue for existing
    attachment files even while new attachments are disabled.
  - Image redaction and bounded event processing remain active independently of the
    upload flag, including for historical images emitted by resumed sessions.
  - At minimum, disabling the feature must never stop management of existing files.
- Enable local-runner support and nspawn support separately, after verification on each
  runner. Development/testing enablement before completion of Slice 5 is allowed, but
  production enablement requires all conditions below.
- Conditions for production enablement:
  - Implementation and verification for the supported runners (`@file` image input,
    rejection of unsupported models, uid shift, etc.)
  - Verified redaction before persistence, bounded parsing/discard, and lifecycle-event
    reconciliation for every enabled runner, including historical-image events
  - Retention deletion support
  - Capacity limits, reservations, and orphan recovery
  - Explicit rejection of unsupported attachment-bearing MCP input before HTTP API
    production enablement (even when MCP attachment forwarding is deferred)
  - Verified resource-exhaustion protections for enabled transports and runners:
    admission control before buffering, bounded aggregate memory, validation deadlines
    and termination, and upload/download deadlines with correct reservation release
  - Verification of Pi image input (both fresh starts and resumes)

## Pre-implementation Verification Items

These are currently unverified; the design will be revised based on the results.

1. **Pi multiple `@file` arguments**: Does
   `pi --mode json ... -- @<generated-prompt-file> @<image1> @<image2>` actually include
   multiple images in the first prompt? Here `@<generated-prompt-file>` is a trusted,
   generated prompt file distinct from user-controlled prompt text; do not assume `--`
   disables Pi's `@file` expansion. Are images passed to the model as image blocks? Are
   paths with extensions required? Verify for both fresh starts and `--session` /
   `--session-dir` resumes, including actual provider requests: use distinguishable
   fixtures and verify actual provider-bound image content against each submitted image
   (accounting for permitted transformations), covering multiple images, mixed supported
   formats, repeated identical images, readable-but-invalid files (Pi cannot decode or
   transform), and missing/unreadable files. Explicitly verify provider-bound image
   count and order match the submission for the **newly submitted user turn** (including
   repeated identical images), that failed delivery sends no partial prompt/image set
   and leaves no partial or duplicate turn eligible for resume (session recovery or
   quarantine if Pi cannot guarantee clean failure), and verify historical images
   separately with distinguishable fixtures and include a text-only follow-up confirming
   historical images are not mistaken for newly submitted attachments. Verify prompt fidelity too: confirm the actual
   provider-bound text matches the submitted prompt for multiline text, Unicode, and
   leading/trailing whitespace, without Pi adding file wrappers or escaping changes; if
   Pi transforms the prompt, require an alternative delivery mechanism preserving
   existing prompt semantics. Verify that literal `@file` references in user-controlled
   prompt text are not recursively expanded: use a readable sentinel file and a
   nonexistent path, assert both remain literal in provider-bound text, no sentinel
   content is transmitted, and no unintended file lookup occurs; require an alternative
   delivery mechanism if recursive expansion occurs. Also verify what happens to images
   retained in Pi session history on resume.
2. **Unsupported models**: When images are passed to a model without image input
   support, does Pi error or silently drop them? Define how capability is determined
   before registration (API pre-rejection) and how capability mismatches detected during
   startup or recovery, before execution begins, produce `StartupError`; failures after
   execution starts follow the existing runtime failure contract. Verify text-only
   follow-ups resuming image-bearing sessions (including after attachment disablement)
   and reject or fail explicitly if Pi would resend images the effective model cannot
   consume. Never allow silent dropping.
3. **Pi JSON events**: With image input, is Base64 included in `message_end` or similar
   events, and does it fit the line length limit? Even with huge events, image content
   must not remain in home-agents logs, error responses, or home-agents-controlled MCP
   adapter logs/traces. External MCP client-side persistence is a residual privacy risk,
   not something home-agents can guarantee to remove.
4. **Helper request limit**: Does the maximum valid serialized helper request,
   including JSON escaping, attachment metadata, prompt, and protocol framing, fit
   within the effective helper limit (currently 64 KiB)? Resolve the 128 KiB prompt vs
   64 KiB helper mismatch without reducing existing prompt support, or verify that the
   prompt travels separately.
5. **nspawn ownership**: In a uid shift environment, can the container's uid 1000 read
   helper-copied attachments read-only? On resume, are newly published attachments
   readable under the resolved UID mapping without recursively changing ownership of
   historical copies or active mounts?
6. **MCP transport and practicality**: Do large Base64 arguments pass through the MCP
   client/transport? Can the MCP client inject images into arguments programmatically?
7. **Image dimensions and decoding**: Can the chosen image library/header parser safely
   validate corruption, truncation, animation, and decode bombs?
8. **Boundary and failure tests**:
   - Exact limit, over limit, invalid Base64, corrupt images, multi-frame images
     (including MPO JPEG and WebP animation flags/`ANMF`)
   - Prompt text beginning with `@` or `-` is treated as literal text, not a file
     reference or CLI option (fresh and resume)
   - DB registration failure, abnormal process termination, GC races, disk full
   - Abnormal termination right after journal persistence / right after DB commit, and
     consistency after replay; replay must not create duplicate registrations or reorder
     or overwrite metadata
   - Fault injection for journal write/rename/sync errors where persistence cannot be
     determined: files remain recoverable and counted against capacity, the submission
     is not reported as a definite rejection, and restart reconciliation handles both
     journal-present and journal-absent outcomes without duplicate registration or
     premature deletion
   - Replay of an older journal after a newer follow-up has committed: newer state is
     preserved and conflicts fail safely
   - Duplicate `attachments` keys, escaped-equivalent duplicate keys (e.g.,
     `attachments` vs `\u0061ttachments`, including escaped-equivalent `data` keys), and
     duplicate fields in attachment objects rejected before deserialization/payload-span
     subtraction
   - No files or journal entries under a conflicting attachment ID (fresh unique ID
     registration allowed without touching existing files)
   - Adversarial JSON nesting depth and high token/element counts rejected during
     parsing
   - Crash after SQLite commit but before journal retirement with matching and
     mismatching attachment metadata: matching is recognized idempotently, mismatch
     fails reconciliation explicitly and preserves files
   - Termination after attachment publication but before journal persistence (including
     partially published multi-file submissions): recovery creates no registration,
     preserves unrelated attachments, accounts for orphaned storage, and reclaims it
     safely
   - Capacity recovery after creation failure, partial write failure, and deletion
     failure combinations
   - Huge event followed by a normal completion event within the configured discard
     bound: state tracking/completion still works and subsequent events are processed;
     exceeding the discard bound separately causes explicit failure, process termination,
     and resource release with bounded memory
   - Oversized event that itself contains the only completion signal (memory-bounded
     state extraction/completion detection)
   - Oversized events containing completion-like strings in user-controlled text,
     nested fields, duplicate lifecycle keys, or malformed/truncated JSON must not
     trigger false completion or other state transitions; subsequent valid events remain
     processable
   - Valid, under-limit events with unexpected nested image payloads, including unknown
     fields on recognized event types (fail-closed logging)
   - Every persisted JSONL line remains parseable JSON after redaction, including
     oversized redacted events
   - Capacity reconciliation with failed inspection fails closed (no zero-usage
     assumption) and recovers after subsequent successful reconciliation
   - Web UI missing/expired/mismatched handle or encoding failure aborts whole submission
     with visible error and no text-only/subset fallback
   - Streaming proxy: trailing non-whitespace within the limit returns 400 validation
     error; trailing whitespace exceeding the wire-size limit returns 413; both produce
     zero registrations and prevent premature upstream completion
   - Huge no-newline stderr: within the discard bound, normal completion detection is
     preserved (stderr content itself is not a completion signal); over the bound,
     explicit failure/process stop/resource release is verified with bounded memory
   - Base64 embedded in an otherwise approved free-text field is not persisted
   - Web UI disconnect after commit: unknown outcome distinguished from definite
     rejection, no automatic retry, reconciliation before resubmission
   - Web UI rapid double submission and attachment removal followed by text-only send
     while encoding is pending (shared in-flight guard; stale callbacks cannot clear it)
   - Web UI navigation/reload after dispatch but before acknowledgement: unresolved
     submission identity/reconciliation state retained without persisting raw images
   - Attachment schema validation: missing/invalid required fields, `null` entries,
     `attachments: null`, and malformed objects rejected with zero registrations; only
     `attachments: []` treated as omission; malformed object never becomes text-only
   - Corrupted persisted `media_type` rejected with `attachment_storage_error`
   - Journal retirement crash injection between journal removal and parent-directory
     fsync: files/capacity retained until safe reconciliation
   - Local runner FIFO substitution fails promptly without starting Pi
   - Maximum valid prompt plus attachment metadata boundary against the effective
     configured helper request limit, including configurations below the protocol
     maximum (or documented separate-prompt invariant); retain 64 KiB as a separate
     protocol-ceiling test if applicable
   - Concurrent deletion/queue-claim and restart: queued attempt cannot start after
     deletion and deleted attempt is not requeued
   - MCP upstream API acknowledgement loss (explicit non-retryable unknown outcome) vs
     downstream MCP response loss (client treats as indeterminate, no auto resubmission)
     for both tools; uncertain journal persistence propagates non-retryable unknown
     outcome
   - Concurrent duplicate MCP request IDs on same connection rejected before dispatch
     with no second API submission; rejection cannot be mistaken for original response
     and original cancellation state/eventual response remain intact. Test concurrent
     duplicate IDs across connections in one session and reuse after reconnecting to the
     same session, asserting atomic rejection before dispatch, exactly one API
     submission, and preserved correlation. Require the reconnect/reuse test unless
     disconnect permanently invalidates the session; a single concurrent connection only
     eliminates the simultaneous cross-connection test
   - MCP otherwise-valid notifications with missing request IDs (including
     attachment-bearing calls) receive no response and no API submission; explicit
     `id: null` receives invalid-request error and no API submission; malformed request
     without ID receives applicable protocol error and no API submission; reused
     completed request ID within a session rejected
   - Duplicate MCP IDs with invalid arguments and reuse of IDs previously rejected
     during validation rejected atomically before any response
   - MCP session-scoped request-ID tracking capacity exhaustion: session expires/rotates
     without allowing previously used IDs to become reusable in the same session;
     outstanding requests retain cancellation and response correlation
   - MCP restart/reconnect/instance handoff with previously dispatched request ID:
     duplicate rejected atomically or session invalidated before accepting requests
   - Replay immediately after journal durability while live registration continues:
     exactly one execution
   - Injected post-rename journal synchronization failure: when persistence remains
     unresolved yields `registration_outcome_unknown` and no definitive rejection;
     separately test successful reconciliation yielding the authoritative outcome
   - Restart after completed and interrupted retention deletion: intentional expiration
     not misclassified as corruption; unavailable attachments never executed
   - GET after expiration / during deletion / after interrupted deletion recovery:
     410/appropriate retention response; unknown/cross-task remains 404
   - Paused replay after journal read, deletion attempted, resume replay: either deletion
     blocks or resumed replay revalidates durable retirement/tombstone; neither metadata
     nor execution eligibility restored; bounded test timeout
   - Execution evidence expired then helper restarts: stale request rejected; genuinely
     new authorized attempt launchable
   - Resume session with historical images but no attachment metadata/marker: treated as
     unknown, not image-free
   - Failed multi-image delivery followed by successful resume: no partial/duplicate
     user turn in persisted history or provider request
   - Model configuration change after registration and incompatible provider fallback
     with images: revalidation/pinning prevents execution
   - Guard IndexedDB transaction abort after write success: no HTTP dispatch
   - Proxy response loss after commit in both buffered and streaming modes:
     indeterminate classification, guard retained, no automatic resubmission
   - Disablement during upload/after reservation/before-after journal publication:
     cutover policy asserted; temporary admission resources released, retained files
     remain charged against storage quotas until durable deletion; replayable
     registrations preserved; verify pre- and post-publication disablement separately
   - Execution evidence expired then new authorization requested for same attempt:
     reauthorization prevented; genuinely new attempt launchable
   - GET paused after retention check, deletion attempted, resume GET: either deletion
     blocks until GET completes, or deletion proceeds after successful synchronized
     descriptor acquisition and GET uses that descriptor without reopening; expiry is
     revalidated after descriptor acquisition before serving; no false integrity alert;
     bounded test timeout
   - Initial registration paused before commit, deletion attempted, resume registration:
     either deletion blocks until registration completes, or deletion commits first and
     resumed registration revalidates tombstone; metadata/eligibility not restored;
     bounded test timeout
   - Paused replay, deletion attempted: either deletion blocks or resumed replay
     revalidates durable retirement/tombstone; bounded test timeout
   - Proxy drops API response after commit: indeterminate classification, guard retained,
     no automatic resubmission
   - Helper recovery after attachment cleanup and execution-record expiration: stale
     launch request rejected, not relaunched
   - Literal `@file` references in prompt text remain literal; sentinel content not
     transmitted and no unintended file lookup
   - Per-task quota restart reconstruction with pre-SQLite files that would cause a
     subsequent registration to exceed per-task limit; unattributable files fail closed
   - Cancellation after dispatch followed by reload: guard survives and prevents
     automatic resubmission
   - Non-identity Content-Encoding rejection on attachment routes; compressed request
     exceeding the non-attachment limit despite a small wire size
   - Oversized or invalid persisted `size_bytes` returns `attachment_storage_error`
     without excessive allocation
   - Validation timeout/worker termination returns definite pre-registration error and
     capacity recovers for subsequent requests
   - Pi readable-but-invalid image causes explicit failure without incomplete provider
     request (fresh and resume)
   - Deletion during active execution waits for termination/mount release or cancels
     and drains the attempt first
   - Concurrent download/deletion: no new downloads after deletion commit, open-fd
     storage accounted until close
   - GET rejects files with appended trailing bytes (size+1/EOF check)
   - Fresh-start and resume provider-request image content checks using distinguishable
     same-format test images (each submitted image exactly once, in order); resume with
     historical images plus multiple new images of the same media type
   - Concurrent upload/parse memory exhaustion (admission control before body buffering)
     and concurrent download memory budget (including slow clients)
   - Stalled uploads cannot permanently exhaust admission capacity (read deadline,
     bounded queue/overload rejection, reservation release on timeout/disconnect/cancel)
   - Stalled decoder: bounded validation time and killable isolated workers; capacity
     stays reserved until background work terminates and buffers are released
   - Download write deadline and reservation release on slow client/timeout/disconnect
   - Feature disablement split: global upload disablement permits an otherwise supported
     historical-image resume with redaction intact; per-runner disablement rejects such
     a resume before image delivery; no image Base64 reaches persisted logs or error
     responses
   - Log removal for oversized input, invalid JSON, and huge input without newlines
     (constant-memory discard)
   - Capacity reservation races between concurrent requests
   - Capacity accounting after DB commit failure (retained files remain counted as used)
     and capacity reconstruction from actual files after process restart
   - Helper rejection of invalid IDs, symlinks, nested bind mounts, and device nodes
     (without copying or activating the device), FIFO rejection without hanging, hash
     mismatch, and correctly hashed file owned by an unauthorized UID; path replacement
     after opening must not cause unverified bytes to be published (copying the
     original verified content or rejecting the operation are both acceptable)
   - Local runner concurrent-growth regression: deterministic append before the
     excess-byte check is rejected with bounded reads; continuous growth still completes
     with bounded work (do not imply immutability after verification)
   - Local runner verification-to-read race: pause after verification, attempt pathname
     replacement, same-inode mutation, and retention deletion before Pi reads; Pi receives
     originally verified bytes or attempt fails before image transmission
   - Pause Pi before pathname read, restart API, trigger cleanup: Pi still reads verified
     content (restart-safe protection or protected immutable staging)
   - Repeated rollback with injected rmdir failures and restart: retained directories
     stay charged against entry quota or further registrations are blocked until durable
     cleanup succeeds (both outcomes acceptable)
   - GET paused after retention check, clock advances past expiry without deletion,
     resume GET: post-acquisition expiry revalidated/closed, no expired content served
   - Web UI oversized selection fails before Base64 encoder invocation/dispatch
   - Disablement between startup authorization and launch: already-authorized execution
     vs queued attempt receiving `StartupError` distinguished
   - Configured attachment root change while managed data exists: immutable root /
     validated migration / durable root identity prevents orphaning
   - Text-only resume after canonical attachment deletion: durable historical-image
     evidence causes fail-closed check for unsupported/unverified models
   - Historical-image marker crash injection (when marker approach is selected):
     immediately before marker durability (Pi must not receive images), immediately
     afterward (conservative false positive acceptable), and after Pi receives images
     (marker survives recovery). For synchronized history-inspection approach, cover
     equivalent crash/recovery: after interrupted delivery, unsupported/unverified model
     cannot resume until absence of historical images is established authoritatively
   - Intentional deletion followed by stale-journal replay: tombstone/retirement
     prevents resurrection and false conflict
   - Retrieval of existing attachment after lowering upload limit still succeeds (stable
     retrieval maximum)
   - MCP duplicate `attachments` and nested `data` keys rejected before deserialization
     for both tools
   - Reload during in-flight submission: guard persisted before dispatch prevents
     automatic resubmission and preserves unresolved state; registration uniqueness
     asserted only when server-side deduplication is supported
   - Repeated successful registration and expiration across tasks/attempts does not leak
     empty directories or entry quota
   - MCP malformed/oversized/deeply-nested/high-cardinality inputs: sanitized errors
     with no Base64/raw-body leakage
   - Helper crash after destination publication but before startup/acknowledgement:
     reuse of identical complete destination, rejection of mismatched destination, and
     cleanup racing with active staging or mounted destinations
   - Helper crash after runner startup but before acknowledgement: retry reconciles the
     existing execution by attempt ID, never starts a second runner, and fails
     explicitly if execution state is indeterminate
   - Concurrent startup retries from two helper processes for the same attempt after a
     lost acknowledgement, including when the original runner has finished and its
     container disappeared; assert no second execution starts
   - Same-inode source mutation during helper copy: publish bytes matching the expected
     digest or reject without publication
   - Attachment path collision and forced duplicate attachment IDs: existing attachment
     bytes and metadata remain unchanged and registration cannot succeed with overwritten
     bytes; identical IDs with different extensions create no files or journal entries
   - Forced cross-attempt attachment ID collision within the same task: existing files
     and metadata remain unchanged, registration remains unambiguous, no unreplayable
     journal is created, and failed publication leaks no capacity. No files or journal
     entries may be created under the conflicting ID; successful registration under a
     fresh unique ID is allowed if existing files and metadata remain unchanged
   - Repeated failures after directory creation but before file creation do not leak
     empty directories or inode/entry quota
   - Helper request sizing: distinguish the protocol-wide maximum from the largest
     request admissible under the current configuration; test acceptance and rejection at
     the effective serialized-size boundary, including JSON escaping, prompt, attachment
     metadata, and framing (including configurations below the protocol maximum). Retain
     64 KiB as a separate protocol-ceiling test if applicable
   - Near-quota publication test with concurrent registrations and interrupted
     publication accounts for peak live bytes/entries
   - Local runner rejects missing/corrupt attachment files before startup
   - Non-attachment request-limit regressions on the 16 MiB routes: 128 KiB prompt and
     256 KiB non-attachment JSON boundaries, with and without valid attachments,
     oversized unknown fields, and excessive JSON whitespace/escapes; `attachments: []`
     with whitespace retains the 256 KiB wire limit
   - Ordinary valid text-only requests retain existing behavior under §2 parser limits
   - Mixed-case field collisions (`attachments`/`Attachments`, `data`/`Data`) rejected
     for HTTP and MCP
   - Existing task directory replaced by symlink to external directory: registration
     fails without creating/deleting external files
   - Paused replay after journal read, intentional deletion attempted, resume replay:
     either deletion blocks until replay finishes, deletion commits first and replay
     observes tombstone, or replay revalidates durable retirement under synchronization
     before applying; metadata/eligibility cannot reappear and no false conflict occurs,
     including after subsequent restart/replay; bounded timeout
   - Helper crash immediately before/after startup side effect, including runner exits
     before reconciliation: launch-intent record prevents unverified relaunch
   - Two-tab simultaneous submissions and crash of owning tab: atomic guard prevents
     duplicate for known pre-dispatch recovery; indeterminate post-dispatch outcomes use
     explicit unknown-outcome handling; ownership-checked release works
   - Interleaved cleanup and acquisition across tabs: stale callback cannot delete newer
     unresolved record (submission-ID-conditioned atomic cleanup)
   - Pause tab A during encoding, recover/submit from tab B, resume A: A does not
     dispatch stale submission or release B's guard
   - Pause tab A after its final ownership check, let tab B recover, resume A: assert
     server-side deduplication if supported; otherwise require explicit ambiguous-outcome
     handling rather than claiming the client-side guard guarantees duplicate prevention
   - Encoding failure after guard acquisition followed by successful retry, including
     after reload: guard released and unresolved record removed
   - Pause after historical-image marker persistence before Pi receives images, attempt
     marker clearance, complete delivery: unsupported-model resume still rejected
   - Image with small dimensions but excessively expanding compressed metadata (PNG
     text/ICC) rejected within budget
   - Helper concurrent truncation/append/same-inode mutation during copy: detected size
     change, premature EOF, excess bytes, or digest mismatch rejected before publication;
     otherwise publication permitted only for the exact expected bytes
   - Crash after deletion commit/file unlink and restart under SQLite sync settings:
     DB rows and files stay consistent
   - Oversized image string preceding valid terminal field, plus oversized lifecycle
     keys/values: parser remains bounded and fail-closed
   - Mixed-case lone alias fields (e.g., `Attachments`) rejected, not ignored
   - Concatenated JSON objects, trailing garbage, and oversized trailing whitespace
     rejected within a single HTTP request / MCP frame; multiple valid independently
     framed JSON-RPC messages on a persistent connection accepted
   - GC paused after final eligibility check, concurrent registration/replay: either
     registration/replay wins and file survives, or deletion wins and registration/replay
     cannot establish a reference to the deleted file
   - Text-only resume paused after history inspection while another attempt introduces
     images: either resume serialized first and cannot consume newly introduced images,
     or it observes images and rejects unsupported model before transmission; invariant:
     no image-bearing request reaches unsupported model
   - Base64 whitespace/CR/LF/noncanonical padding/nonzero pad bits rejected
   - Crash after unlink before parent-directory fsync and fsync failure: capacity not
     released prematurely
   - Replay identity mismatch with identical IDs/attachment metadata but different
     prompt fails explicitly without overwriting
   - Crash immediately after publication, retry with two distinct attachment records
     from the original submission in reversed order (same task/attempt identity):
     rejected without starting a runner
   - Direct and proxied non-identity `Content-Encoding` requests rejected equivalently
     before admission/buffering with zero registrations; compressed request expanding
     beyond body limit rejected without registration
   - MCP malformed UTF-8/unpaired surrogates always rejected; adjacent out-of-range
     numeric request IDs rejected or preserved losslessly without miscorrelation
   - Runner configuration change between registration and startup (global flag vs
     per-runner enablement, independently, including restart recovery): expected policy
     asserted; loss of runner capability prevents execution rather than silently
     dropping attachments
   - Two exactly 4 MiB attachments pass Base64 length/decoded-total boundaries
   - Crash/restart with flag disabled at each registration boundary: preserve committed
     registrations and replay durable journals even if DB registration has not completed;
     reclaim only submissions definitively established as unregistered and non-replayable
   - Oversized/malformed/truncated terminal events including EOF without newline yield
     explicit failure or indeterminate outcome, not indefinite running (within discard
     bound, normal completion detection and subsequent-event processing preserved;
     beyond bound, explicit failure/termination/resource release)
   - Boundary tests for non-attachment byte accounting: excessive whitespace, escaped
     Base64 payloads, escaped-equivalent duplicate keys, and duplicate attachment fields
   - Rejection of attachment retrieval from another task; mount isolation for past
     attempts
   - Regression for existing clients without attachments and existing databases
   - No leakage into logs / error responses / home-agents-controlled MCP adapter logs
     and traces for huge image-bearing events

## Proposed Implementation Slices

1. API types, validation, storage, retrieval routes, SQLite schema, capacity reservation,
   and feature flag (existing clients without attachments remain supported subject to
   the compatibility exceptions in §1; reject requests with nonempty `attachments`
   arrays while the flag is disabled). Enforce finite root-wide and per-task
   byte limits plus entry-count limits (including temporary, orphaned, and directory
   entries; empty directories may be excluded only after durable removal, and failed
   cleanup must remain charged against the entry-count limit or block further
   registrations until cleanup succeeds) before any enablement, including
   development/testing. Integrate
   attachment publication and metadata registration with the existing journal and replay
   protocol, including crash recovery, idempotent replay, and capacity reconstruction.
   Verify these invariants before enabling attachment-bearing requests in any
   environment.
2. Implement local-runner `@path` passing together with the applicable §7 bounded,
   fail-closed log parsing/redaction and lifecycle-event reconciliation; verify those
   protections before any development/testing-only flag enablement for the local runner.
3. Implement the Web UI composer/display and `web/dev-server.mjs` support together (for
   development).
4. nspawn helper metadata passing, safe copy, per-attempt read-only mount, and resume
   support. Verify the applicable §7 bounded, fail-closed log parsing/redaction and
   lifecycle-event reconciliation for nspawn (including resumed attempts) before any
   development/testing-only flag enablement for nspawn.
5. Finish retention deletion, orphan recovery, and production-readiness verification of
   the capacity enforcement already required in Slice 1 (prerequisites for production
   enablement). Production enablement is allowed only after this slice completes.
6. Optional MCP adapter attachment forwarding (implement only if the MCP
   practicality/transport verification passes; not a prerequisite for Slice 5 or
   production enablement). Explicit rejection of unsupported `attachments` input in the
   MCP adapter must be implemented in Slice 1 (before any attachment feature enablement,
   including development/testing in environments exposing MCP) so an
   unknown-field-stripping validator cannot silently turn an attachment-bearing
   submission into text-only. Include case-variant attachment aliases (e.g.,
   `Attachments`) in this early rejection and regression tests. This mandatory rejection applies to MCP tools without
   attachment support; tools that implement attachment support follow the API's
   empty-array semantics. Add regression coverage for both cases with separate
   expectations: MCP tools without attachment support reject any `attachments` field
   (including `[]`) without registering a task or attempt; attachment-capable tools
   treat `[]` as omission, forward valid nonempty arrays, and reject invalid or
   unsupported submissions without registration. Attachment-capable tools must also
   continue rejecting noncanonical case variants (e.g., `Attachments`) before
   unknown-field stripping, including when both `attachments` and `Attachments` are
   present; add regression tests asserting no registration.

## Open Questions

- Image-only submissions (empty `prompt`) are not supported in v1; whether to support
  them in future versions remains undecided.
- How to handle GIF / APNG / animated WebP in the future (v1 is still images only).
- When to add text file attachments.
- Concrete limits for image dimensions/total pixels, and which library to use for image
  validation (finite dimension/pixel limits and a resource-bounded validator must be
  selected and verified before any attachment enablement, including development/testing).
- Retention period and deletion command specification for API canonical copies (same as
  logs or managed separately).
- How to determine model image capability before registration (mechanism/configuration),
  and how capability mismatches detected during startup/recovery surface as
  `StartupError` before execution begins.
- Whether MCP practicality/transport verification passes; if not, defer MCP attachment
  support. Deferring MCP attachment forwarding does not block HTTP API or Web UI
  release, provided the MCP adapter explicitly rejects unsupported attachment input
  without registering a task or attempt.
- Overall attachment-root capacity limit value, per-task cumulative limit, and
  entry-count limit values (including directory entries; retained empty directories must
  count against the entry limit until durably removed, or further registrations must be
  blocked until cleanup succeeds, including after restart; capacity enforcement is
  mandatory; concrete values are configurable).

## References

- `backend/src/HomeAgents/API/Types.hs` (request types and limits)
- `backend/src/HomeAgents/Runner.hs` (local Pi launch and log reading)
- `backend/src/HomeAgents/Container/Nspawn.hs` / `Container/Helper.hs` (nspawn and socket
  protocol)
- `backend/src/HomeAgents/Types/Core.hs` / `Types/Session.hs` (TaskSpec / Attempt /
  Session JSON)
- `backend/src/HomeAgents/Persistence/Schema.hs` (SQLite schema)
- `web/dev-server.mjs` / `web/src/Main.elm` / `web/src/Api.elm` (Web UI and proxy)
- `mcp-adapter/src/mcpServer.ts` (MCP tool inputs)
- Pi CLI documentation (`@path` includes a text file or image in the first prompt)
- ADR-0022 (nspawn resume), ADR-0024–0026 (retention deletion), ADR-0029 (workspace
  editing)
