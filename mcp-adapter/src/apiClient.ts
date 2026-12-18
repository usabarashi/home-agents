import type { AdapterConfig } from "./config.js";

export interface StartTaskInput {
  prompt: string;
  repository?: string;
  research_repository?: string;
  pull_request?: number;
  publication?: { mode: "create_draft_pr" };
  model?: string;
  resources?: {
    cpu?: number;
    memory_mib?: number;
    timeout_seconds?: number;
  };
}

export interface StartTaskResponse {
  task_id: string;
}

export function isValidTaskId(value: string): boolean {
  return /^[A-Za-z0-9_][A-Za-z0-9._-]{0,127}$/.test(value);
}

export function isValidOperationId(value: string): boolean {
  return /^[A-Za-z0-9_][A-Za-z0-9._-]{0,255}$/.test(value);
}

const allowedErrorCodes = new Set([
  "api_timeout",
  "api_unavailable",
  "approval_expired",
  "approval_snapshot_mismatch",
  "attempt_not_current",
  "attempt_not_found",
  "audit_busy",
  "audit_corrupt",
  "audit_directory_unavailable",
  "audit_directory_unsafe",
  "audit_path_unavailable",
  "audit_path_unsafe",
  "audit_unavailable",
  "audit_write_failed",
  "base_manifest_invalid",
  "base_manifest_mismatch",
  "base_manifest_missing",
  "base_manifest_unreadable",
  "base_manifest_write_failed",
  "broker_unavailable",
  "empty_update",
  "file_conflict",
  "file_not_found",
  "file_not_regular",
  "file_not_text",
  "file_too_large",
  "github_broker_unavailable",
  "github_checkout_failed",
  "github_checkout_sha_failed",
  "github_checkout_unavailable",
  "github_invalid_response",
  "github_policy_error",
  "github_repository_denied",
  "github_transport_failed",
  "github_unavailable",
  "http_error",
  "internal_error",
  "invalid_approval",
  "invalid_authorization",
  "invalid_checkout_token",
  "invalid_commit_request",
  "invalid_cursor",
  "invalid_default_branch",
  "invalid_fetch_request",
  "invalid_host",
  "invalid_merge_method",
  "invalid_merge_request",
  "invalid_path",
  "invalid_pull_request",
  "invalid_push_request",
  "invalid_repository_url",
  "invalid_request",
  "invalid_response",
  "invalid_snapshot",
  "invalid_state",
  "invalid_task_id",
  "invalid_timestamp",
  "invalid_update_request",
  "invalid_workspace",
  "listing_too_large",
  "log_cursor_too_old",
  "merge_base_changed",
  "merge_ci_failed",
  "merge_ci_pending",
  "merge_ci_unavailable",
  "merge_evidence_incomplete",
  "merge_failed",
  "merge_head_changed",
  "merge_in_progress",
  "merge_invalid_state",
  "merge_method_conflict",
  "merge_not_found",
  "merge_not_ready",
  "merge_outcome_unknown",
  "merge_pending",
  "merge_permission_denied",
  "merge_policy_changed",
  "merge_policy_denied",
  "merge_pr_mismatch",
  "merge_pr_not_ready",
  "merge_rate_limited",
  "merge_reconciliation_required",
  "merge_replay_mismatch",
  "missing_evidence",
  "model_override_unavailable",
  "not_found",
  "not_ready",
  "preparation_failed",
  "publication_attempt_mismatch",
  "publication_base_changed",
  "publication_conflict",
  "publication_exists",
  "publication_not_commit_pending",
  "publication_not_found",
  "publication_policy_denied",
  "publication_preparation_failed",
  "publication_preparing",
  "publication_unavailable",
  "pull_request_base_changed",
  "pull_request_changed",
  "pull_request_denied",
  "pull_request_head_changed",
  "pull_request_head_mismatch",
  "pull_request_merge_unavailable",
  "pull_request_mismatch",
  "pull_request_missing",
  "pull_request_not_found",
  "pull_request_not_open",
  "pull_request_unavailable",
  "pull_request_update_unavailable",
  "read_only",
  "repository_busy",
  "repository_checkout_unavailable",
  "repository_clone_failed",
  "repository_denied",
  "repository_identity_changed",
  "repository_identity_mismatch",
  "repository_not_allowed",
  "repository_not_editable",
  "repository_unavailable",
  "research_repository_unavailable",
  "response_too_large",
  "resume_claim_unknown",
  "resume_deleted",
  "resume_interrupted_unverified",
  "resume_io_failed",
  "resume_launch_unknown",
  "resume_not_stopped",
  "resume_requires_unprivileged_runner",
  "resume_session_missing",
  "resume_state_missing",
  "resume_state_unreadable",
  "resume_status_failed",
  "resume_unavailable",
  "resume_workspace_missing",
  "session_ambiguous",
  "session_invalid",
  "session_missing",
  "session_not_found",
  "task_not_cancellable",
  "task_not_editable",
  "task_not_found",
  "task_not_publishable",
  "task_not_resumable",
  "task_publication_unavailable",
  "timeout",
  "unavailable",
  "update_delta_changed",
  "update_evidence_incomplete",
  "update_failed",
  "update_in_progress",
  "update_invalid_state",
  "update_not_found",
  "update_outcome_unknown",
  "update_pending",
  "update_permission_denied",
  "update_policy_changed",
  "update_policy_denied",
  "update_rate_limited",
  "update_reconciliation_conflict",
  "update_reconciliation_required",
  "update_replay_mismatch",
  "upstream_unavailable",
  "workflow_change_denied",
  "workspace_exists",
  "workspace_missing",
  "workspace_not_editable",
  "workspace_read_only",
  "workspace_unavailable",
]);

export function normalizeErrorCode(code: string): string {
  return allowedErrorCodes.has(code) ? code : "http_error";
}

export function safeErrorMessage(code: string): string {
  const normalized = normalizeErrorCode(code);
  switch (normalized) {
    case "api_timeout":
      return "home-agents API request timed out; the operation may have succeeded";
    case "api_unavailable":
      return "home-agents API is unavailable";
    case "invalid_response":
      return "home-agents API returned an invalid response";
    case "http_error":
      return "home-agents API request failed";
    default:
      return normalized.replaceAll("_", " ");
  }
}

export interface ResumeTaskResponse {
  task_id: string;
  attempt_id: string;
  state: string;
}

export interface ListSessionsInput {
  limit?: number;
  cursor?: string;
}

export interface ApiClient {
  startTask(input: StartTaskInput): Promise<StartTaskResponse>;
  getStatus(taskId: string): Promise<unknown>;
  resumeTask(taskId: string): Promise<ResumeTaskResponse>;
  listSessions(input: ListSessionsInput): Promise<unknown>;
  getSession(sessionId: string): Promise<unknown>;
  requestPublication(taskId: string): Promise<unknown>;
  getPublicationStatus(taskId: string, operationId: string): Promise<unknown>;
  getPullRequestCi(taskId: string): Promise<unknown>;
  requestPullRequestMerge(taskId: string, mergeMethod?: string): Promise<unknown>;
  getPullRequestMergeStatus(taskId: string, operationId: string): Promise<unknown>;
  requestPullRequestUpdate(taskId: string): Promise<unknown>;
  getPullRequestUpdateStatus(taskId: string, operationId: string): Promise<unknown>;
}

export class ApiError extends Error {
  readonly code: string;
  readonly status: number;

  constructor(code: string, message: string, status = 0) {
    super(message);
    this.name = "ApiError";
    this.code = code;
    this.status = status;
  }
}

type FetchLike = typeof fetch;

export function createApiClient(config: AdapterConfig, fetchImpl: FetchLike = fetch): ApiClient {
  async function request(path: string, init: RequestInit, timeoutMessage: string, timeoutMs = config.apiTimeoutMs): Promise<unknown> {
    const controller = new AbortController();
    const timeout = setTimeout(() => controller.abort(), timeoutMs);
    try {
      const response = await fetchImpl(`${config.apiUrl}${path}`, {
        ...init,
        headers: {
          "Content-Type": "application/json",
          "X-Home-Agents-Client": config.clientLabel,
          ...init.headers,
        },
        signal: controller.signal,
      });
      if (!response.ok) {
        let code = "http_error";
        try {
          const body = (await response.json()) as { error?: { code?: unknown } };
          if (typeof body.error?.code === "string") code = normalizeErrorCode(body.error.code);
        } catch {}
        throw new ApiError(code, safeErrorMessage(code), response.status);
      }
      return await response.json();
    } catch (error) {
      if (error instanceof ApiError) throw error;
      if (controller.signal.aborted) throw new ApiError("api_timeout", timeoutMessage);
      throw new ApiError("api_unavailable", "home-agents API is unavailable");
    } finally {
      clearTimeout(timeout);
    }
  }

  return {
    async startTask(input) {
      const body = await request(
        "/v1/tasks",
        {
          method: "POST",
          body: JSON.stringify(input),
        },
        "home-agents API request timed out; task start may have succeeded",
        config.startTimeoutMs,
      );
      if (typeof body !== "object" || body === null || typeof (body as StartTaskResponse).task_id !== "string") {
        throw new ApiError("invalid_response", "home-agents API returned an invalid response");
      }
      return body as StartTaskResponse;
    },
    async getStatus(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(`/v1/tasks/${encodeURIComponent(taskId)}`, { method: "GET" }, "home-agents API request timed out");
    },
    async resumeTask(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      const body = await request(
        `/v1/tasks/${encodeURIComponent(taskId)}/resume`,
        { method: "POST" },
        "home-agents API request timed out; resume may have succeeded",
      );
      if (
        typeof body !== "object" ||
        body === null ||
        typeof (body as ResumeTaskResponse).task_id !== "string" ||
        typeof (body as ResumeTaskResponse).attempt_id !== "string" ||
        typeof (body as ResumeTaskResponse).state !== "string" ||
        (body as ResumeTaskResponse).task_id !== taskId
      ) {
        throw new ApiError("invalid_response", "home-agents API returned an invalid response");
      }
      return body as ResumeTaskResponse;
    },
    async listSessions(input) {
      if (input.cursor !== undefined && !isValidTaskId(input.cursor)) {
        throw new ApiError("invalid_request", "invalid cursor");
      }
      const query = new URLSearchParams();
      if (input.limit !== undefined) query.set("limit", String(input.limit));
      if (input.cursor !== undefined) query.set("cursor", input.cursor);
      const suffix = query.size === 0 ? "" : `?${query.toString()}`;
      return request(`/v1/sessions${suffix}`, { method: "GET" }, "home-agents API request timed out");
    },
    async getSession(sessionId) {
      if (!isValidTaskId(sessionId)) {
        throw new ApiError("invalid_request", "invalid session_id");
      }
      return request(`/v1/sessions/${encodeURIComponent(sessionId)}`, { method: "GET" }, "home-agents API request timed out");
    },
    async requestPublication(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/publications`,
        { method: "POST", body: "{}" },
        "home-agents API request timed out; publication request may have succeeded",
      );
    },
    async getPublicationStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      if (!isValidOperationId(operationId)) {
        throw new ApiError("invalid_request", "invalid operation_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/publications/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    async getPullRequestCi(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-ci`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    async requestPullRequestMerge(taskId, mergeMethod) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      const body = mergeMethod === undefined ? {} : { merge_method: mergeMethod };
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-merges`,
        { method: "POST", body: JSON.stringify(body) },
        "home-agents API request timed out; merge request may have succeeded",
      );
    },
    async getPullRequestMergeStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      if (!isValidOperationId(operationId)) {
        throw new ApiError("invalid_request", "invalid operation_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-merges/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    async requestPullRequestUpdate(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-updates`,
        { method: "POST", body: "{}" },
        "home-agents API request timed out; pull request update request may have succeeded",
      );
    },
    async getPullRequestUpdateStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      if (!isValidOperationId(operationId)) {
        throw new ApiError("invalid_request", "invalid operation_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-updates/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
  };
}
