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
        let message = "home-agents API request failed";
        try {
          const body = (await response.json()) as { error?: { code?: unknown; message?: unknown } };
          if (typeof body.error?.code === "string") code = body.error.code;
          if (typeof body.error?.message === "string") message = body.error.message;
        } catch {}
        throw new ApiError(code, message, response.status);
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
    getStatus(taskId) {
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
    listSessions(input) {
      const query = new URLSearchParams();
      if (input.limit !== undefined) query.set("limit", String(input.limit));
      if (input.cursor !== undefined) query.set("cursor", input.cursor);
      const suffix = query.size === 0 ? "" : `?${query.toString()}`;
      return request(`/v1/sessions${suffix}`, { method: "GET" }, "home-agents API request timed out");
    },
    getSession(sessionId) {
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
    getPublicationStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/publications/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    getPullRequestCi(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-ci`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    requestPullRequestMerge(taskId, mergeMethod) {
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
    getPullRequestMergeStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-merges/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
    requestPullRequestUpdate(taskId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-updates`,
        { method: "POST", body: "{}" },
        "home-agents API request timed out; pull request update request may have succeeded",
      );
    },
    getPullRequestUpdateStatus(taskId, operationId) {
      if (!isValidTaskId(taskId)) {
        throw new ApiError("invalid_request", "invalid task_id");
      }
      return request(
        `/v1/tasks/${encodeURIComponent(taskId)}/pull-request-updates/${encodeURIComponent(operationId)}`,
        { method: "GET" },
        "home-agents API request timed out",
      );
    },
  };
}
