import { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import type { CallToolResult } from "@modelcontextprotocol/sdk/types.js";
import { z } from "zod";
import {
  ApiError,
  isValidTaskId,
  normalizeErrorCode,
  safeErrorMessage,
  type ApiClient,
} from "./apiClient.js";

const maxPromptChars = 131072;
const maxRepositoryChars = 2048;
const maxModelChars = 128;
const maxResourceValue = 86400;
const maxAttachments = 4;
const maxAttachmentBase64Chars = 5592408;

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

const resourcesSchema = z.object({
  cpu: z.number().int().positive().max(maxResourceValue).optional(),
  memory_mib: z.number().int().positive().max(maxResourceValue).optional(),
  timeout_seconds: z.number().int().positive().max(maxResourceValue).optional(),
});

const attachmentSchema = z.object({
  name: z.string().min(1).max(255).optional(),
  media_type: z.enum(["image/png", "image/jpeg", "image/webp"]),
  data: z
    .string()
    .min(4)
    .max(maxAttachmentBase64Chars)
    .regex(/^[A-Za-z0-9+/]+={0,2}$/, "invalid base64 attachment data")
    .refine((value) => value.length % 4 === 0, "invalid base64 attachment data"),
}).strict();

function base64DecodedBytes(value: string): number {
  const padding = value.endsWith("==") ? 2 : value.endsWith("=") ? 1 : 0;
  return (value.length * 3) / 4 - padding;
}

const attachmentsSchema = z
  .array(attachmentSchema)
  .max(maxAttachments)
  .refine(
    (attachments) =>
      attachments.reduce((sum, attachment) => sum + base64DecodedBytes(attachment.data), 0) <= 8 * 1024 * 1024,
    "attachments are too large",
  );

const startTaskSchema = z.object({
  prompt: z.string().min(1).max(maxPromptChars),
  repository: z.string().max(maxRepositoryChars).optional(),
  research_repository: z.string().max(maxRepositoryChars).optional(),
  pull_request: z.number().int().positive().max(1000000000).optional(),
  publication: z.object({ mode: z.enum(["create_draft_pr", "create_pr"]) }).optional(),
  model: z.string().max(maxModelChars).optional(),
  resources: resourcesSchema.optional(),
  attachments: attachmentsSchema.optional(),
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

const sendMessageSchema = z.object({
  task_id: taskIdSchema,
  prompt: z.string().min(1).max(maxPromptChars),
  model: z.string().max(maxModelChars).optional(),
  attachments: attachmentsSchema.optional(),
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

function projectAttachment(value: unknown): unknown {
  return pick(value, ["id", "name", "media_type", "size", "sha256"]);
}

function projectSessionAttempt(value: unknown): unknown {
  const result = pick(value, ["attempt_id", "state", "prompt", "started_at", "finished_at", "attachments"]) as JsonObject;
  if (Object.prototype.hasOwnProperty.call(result, "attachments")) {
    result.attachments = mapProjection(result.attachments, projectAttachment);
  }
  return result;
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
    "send_message",
    {
      title: "Send message",
      description:
        "Continue a finished task by starting a new attempt in its existing workspace and Pi session with the supplied follow-up prompt (and optional model override). Does not steer a running task.",
      inputSchema: sendMessageSchema,
    },
    async (input) => {
      try {
        const response = await api.sendMessage(input.task_id, {
          prompt: input.prompt,
          ...(input.model !== undefined ? { model: input.model } : {}),
          ...(input.attachments !== undefined ? { attachments: input.attachments } : {}),
        });
        return success(pick(response, ["task_id", "attempt_id", "state"]));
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
