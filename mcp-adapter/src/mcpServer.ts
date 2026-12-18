import { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import type { CallToolResult } from "@modelcontextprotocol/sdk/types.js";
import { z } from "zod";
import {
  ApiError,
  isValidOperationId,
  isValidTaskId,
  normalizeErrorCode,
  safeErrorMessage,
  type ApiClient,
} from "./apiClient.js";

const maxPromptChars = 131072;
const maxRepositoryChars = 2048;
const maxModelChars = 128;
const maxResourceValue = 86400;

const taskIdSchema = z
  .string()
  .min(1)
  .max(128)
  .refine(isValidTaskId, "invalid task_id");
const sessionIdSchema = z
  .string()
  .min(1)
  .max(128)
  .refine(isValidTaskId, "invalid session_id");
const operationIdSchema = z
  .string()
  .min(1)
  .max(256)
  .refine(isValidOperationId, "invalid operation_id");

const resourcesSchema = z.object({
  cpu: z.number().int().positive().max(maxResourceValue).optional(),
  memory_mib: z.number().int().positive().max(maxResourceValue).optional(),
  timeout_seconds: z.number().int().positive().max(maxResourceValue).optional(),
});

const startTaskSchema = z.object({
  prompt: z.string().min(1).max(maxPromptChars),
  repository: z.string().max(maxRepositoryChars).optional(),
  research_repository: z.string().max(maxRepositoryChars).optional(),
  pull_request: z.number().int().positive().max(1000000000).optional(),
  publication: z.object({ mode: z.literal("create_draft_pr") }).optional(),
  model: z.string().max(maxModelChars).optional(),
  resources: resourcesSchema.optional(),
});

const getStatusSchema = z.object({
  task_id: taskIdSchema,
});

const listSessionsSchema = z.object({
  limit: z.number().int().min(1).max(100).optional(),
  cursor: taskIdSchema.optional(),
});

const getSessionSchema = z.object({
  session_id: sessionIdSchema,
});

const resumeTaskSchema = z.object({
  task_id: taskIdSchema,
});

const requestPublicationSchema = z.object({
  task_id: taskIdSchema,
});

const getPublicationStatusSchema = z.object({
  task_id: taskIdSchema,
  operation_id: operationIdSchema,
});

const taskIdObjectSchema = z.object({
  task_id: taskIdSchema,
});

type JsonObject = Record<string, unknown>;

function isObject(value: unknown): value is JsonObject {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

function pick(value: unknown, keys: readonly string[]): unknown {
  if (!isObject(value)) return value;
  const result: JsonObject = {};
  for (const key of keys) {
    if (Object.prototype.hasOwnProperty.call(value, key)) result[key] = value[key];
  }
  return result;
}

function mapProjection(value: unknown, project: (item: unknown) => unknown): unknown {
  return Array.isArray(value) ? value.map(project) : value;
}

function projectClient(value: unknown): unknown {
  return pick(value, ["label"]);
}

function projectLogEntry(value: unknown): unknown {
  return pick(value, ["seq", "ts", "stream", "level", "message"]);
}

function projectPullRequestBinding(value: unknown): unknown {
  return pick(value, [
    "pull_request_number",
    "pull_request_id",
    "base_ref",
    "base_sha",
    "head_repository_id",
    "head_ref",
    "head_sha",
  ]);
}

function projectRepositoryBinding(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, [
    "repository_url",
    "repository_id",
    "owner_id",
    "owner_login",
    "repository_name",
    "installation_id",
    "capability",
    "default_branch",
    "pull_request",
    "publication_mode",
  ]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "pull_request")) {
    result.pull_request = projectPullRequestBinding(result.pull_request);
  }
  return result;
}

function projectPublication(value: unknown): unknown {
  return pick(value, [
    "operation_id",
    "task_id",
    "attempt_id",
    "repository_id",
    "installation_id",
    "branch",
    "base_ref",
    "base_sha",
    "parent_sha",
    "merge_base_sha",
    "expected_old_sha",
    "snapshot_digest",
    "payload_digest",
    "revision",
    "preparation_generation",
    "inclusion_manifest",
    "state",
    "pr_id",
    "pr_number",
    "commit_sha",
    "tree_sha",
    "operator_uid",
    "requested_at",
    "snapshot_at",
    "approved_at",
    "rejected_at",
    "consumed_at",
    "expires_at",
    "error_code",
  ]);
}

function projectMerge(value: unknown): unknown {
  return pick(value, [
    "operation_id",
    "task_id",
    "attempt_id",
    "revision",
    "repository_id",
    "pull_request_number",
    "pull_request_id",
    "head_repository_id",
    "head_sha",
    "base_ref",
    "base_sha",
    "merge_method",
    "policy_digest",
    "payload_digest",
    "state",
    "merge_commit_sha",
    "operator_uid",
    "requested_at",
    "approved_at",
    "rejected_at",
    "consumed_at",
    "expires_at",
    "error_code",
  ]);
}

function projectUpdate(value: unknown): unknown {
  return pick(value, [
    "operation_id",
    "task_id",
    "attempt_id",
    "revision",
    "repository_id",
    "installation_id",
    "pull_request_number",
    "expected_head_sha",
    "snapshot_digest",
    "tree_sha",
    "payload_digest",
    "state",
    "new_commit_sha",
    "operator_uid",
    "requested_at",
    "approved_at",
    "rejected_at",
    "consumed_at",
    "expires_at",
    "error_code",
  ]);
}

function projectTaskStatus(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, [
    "task_id",
    "attempt_id",
    "state",
    "step",
    "created_at",
    "updated_at",
    "started_at",
    "finished_at",
    "recent_logs",
    "changed_files",
    "exit",
    "reason",
    "client",
    "repository_binding",
    "publication",
  ]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "recent_logs")) {
    result.recent_logs = mapProjection(result.recent_logs, projectLogEntry);
  }
  if (Object.prototype.hasOwnProperty.call(result, "exit")) {
    result.exit = pick(result.exit, ["code"]);
  }
  if (Object.prototype.hasOwnProperty.call(result, "client")) {
    result.client = projectClient(result.client);
  }
  if (Object.prototype.hasOwnProperty.call(result, "repository_binding")) {
    result.repository_binding = projectRepositoryBinding(result.repository_binding);
  }
  if (Object.prototype.hasOwnProperty.call(result, "publication")) {
    result.publication = projectPublication(result.publication);
  }
  return result;
}

function projectSessionSummary(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, [
    "task_id",
    "created_at",
    "updated_at",
    "state",
    "prompt_excerpt",
    "repository",
    "client",
  ]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "client")) {
    result.client = projectClient(result.client);
  }
  return result;
}

function projectSessionInfo(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, [
    "task_id",
    "created_at",
    "updated_at",
    "state",
    "prompt",
    "repository",
    "client",
  ]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "client")) {
    result.client = projectClient(result.client);
  }
  return result;
}

function projectSessionAttempt(value: unknown): unknown {
  return pick(value, ["attempt_id", "state", "prompt", "started_at", "finished_at"]);
}

function projectSessionDetail(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, ["session", "attempts", "changed_files", "log_cursor"]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "session")) {
    result.session = projectSessionInfo(result.session);
  }
  if (Object.prototype.hasOwnProperty.call(result, "attempts")) {
    result.attempts = mapProjection(result.attempts, projectSessionAttempt);
  }
  return result;
}

function projectSessionsPage(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, ["items", "next_cursor"]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "items")) {
    result.items = mapProjection(result.items, projectSessionSummary);
  }
  return result;
}

function projectCheckRun(value: unknown): unknown {
  return pick(value, ["id", "name", "status", "conclusion", "head_sha", "app_id", "app_slug"]);
}

function projectCommitStatus(value: unknown): unknown {
  return pick(value, ["context", "state", "head_sha", "creator_id", "creator_login"]);
}

function projectPullRequestCi(value: unknown): unknown {
  if (!isObject(value)) return value;
  const result = pick(value, [
    "task_id",
    "repository_id",
    "pull_request_number",
    "head_sha",
    "complete",
    "state",
    "reason",
    "check_runs",
    "statuses",
  ]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "check_runs")) {
    result.check_runs = mapProjection(result.check_runs, projectCheckRun);
  }
  if (Object.prototype.hasOwnProperty.call(result, "statuses")) {
    result.statuses = mapProjection(result.statuses, projectCommitStatus);
  }
  return result;
}

function success(value: unknown): CallToolResult {
  return {
    content: [{ type: "text", text: JSON.stringify(value, null, 2) }],
  };
}

function failure(error: unknown): CallToolResult {
  if (error instanceof ApiError) {
    const code = normalizeErrorCode(error.code);
    return {
      isError: true,
      content: [{ type: "text", text: `${code}: ${safeErrorMessage(code)}` }],
    };
  }
  return {
    isError: true,
    content: [{ type: "text", text: "home-agents request failed" }],
  };
}

export function createMcpServer(api: ApiClient): McpServer {
  const server = new McpServer({ name: "home-agents", version: "0.1.0" });

  server.registerTool(
    "start_task",
    {
      title: "Start task",
      description: "Submit a coding task to home-agents and return its task ID.",
      inputSchema: startTaskSchema,
    },
    async (input) => {
      try {
        return success(pick(await api.startTask(input), ["task_id"]));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_status",
    {
      title: "Get task status",
      description: "Return the current state, step, recent logs, and changed files for a task.",
      inputSchema: getStatusSchema,
    },
    async ({ task_id }) => {
      try {
        return success(projectTaskStatus(await api.getStatus(task_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "resume_task",
    {
      title: "Resume task",
      description: "Start a new attempt for a finished task, reusing its local session and workspace.",
      inputSchema: resumeTaskSchema,
    },
    async ({ task_id }) => {
      try {
        return success(pick(await api.resumeTask(task_id), ["task_id", "attempt_id", "state"]));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "request_publication",
    {
      title: "Request publication",
      description: "Request operator approval to publish a succeeded task to GitHub. Captures an immutable snapshot and returns a pending publication operation; this does not approve or write to GitHub.",
      inputSchema: requestPublicationSchema,
    },
    async ({ task_id }) => {
      try {
        return success(projectPublication(await api.requestPublication(task_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_publication_status",
    {
      title: "Get publication status",
      description: "Return the current state and metadata of a requested publication operation.",
      inputSchema: getPublicationStatusSchema,
    },
    async ({ task_id, operation_id }) => {
      try {
        return success(projectPublication(await api.getPublicationStatus(task_id, operation_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_pull_request_ci",
    {
      title: "Get pull request CI",
      description: "Return gateway-observed checks and commit statuses for the exact head commit of a task bound to a pull request.",
      inputSchema: taskIdObjectSchema,
    },
    async ({ task_id }) => {
      try {
        return success(projectPullRequestCi(await api.getPullRequestCi(task_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "request_pull_request_merge",
    {
      title: "Request pull request merge",
      description: "Request operator approval to merge the pull request bound to a succeeded task. Verifies gateway policy and stores a pending merge operation; this does not merge.",
      inputSchema: z.object({
        task_id: taskIdSchema,
        merge_method: z.enum(["merge", "squash", "rebase"]).optional(),
      }),
    },
    async ({ task_id, merge_method }) => {
      try {
        return success(projectMerge(await api.requestPullRequestMerge(task_id, merge_method)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_pull_request_merge_status",
    {
      title: "Get pull request merge status",
      description: "Return the current state and metadata of a pull request merge operation.",
      inputSchema: z.object({
        task_id: taskIdSchema,
        operation_id: operationIdSchema,
      }),
    },
    async ({ task_id, operation_id }) => {
      try {
        return success(projectMerge(await api.getPullRequestMergeStatus(task_id, operation_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "request_pull_request_update",
    {
      title: "Request pull request update",
      description: "Request operator approval to push the fixed task workspace snapshot to the existing pull request head branch. Prepares and verifies an immutable update operation; this does not push.",
      inputSchema: taskIdObjectSchema,
    },
    async ({ task_id }) => {
      try {
        return success(projectUpdate(await api.requestPullRequestUpdate(task_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_pull_request_update_status",
    {
      title: "Get pull request update status",
      description: "Return the state and metadata of a pull request head update operation.",
      inputSchema: z.object({
        task_id: taskIdSchema,
        operation_id: operationIdSchema,
      }),
    },
    async ({ task_id, operation_id }) => {
      try {
        return success(projectUpdate(await api.getPullRequestUpdateStatus(task_id, operation_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "list_sessions",
    {
      title: "List sessions",
      description: "List past task sessions, newest first.",
      inputSchema: listSessionsSchema,
    },
    async (input) => {
      try {
        return success(projectSessionsPage(await api.listSessions(input)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  server.registerTool(
    "get_session",
    {
      title: "Get session",
      description: "Return one session with its attempts and log cursor.",
      inputSchema: getSessionSchema,
    },
    async ({ session_id }) => {
      try {
        return success(projectSessionDetail(await api.getSession(session_id)));
      } catch (error) {
        return failure(error);
      }
    },
  );

  return server;
}
