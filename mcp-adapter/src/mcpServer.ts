import { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import type { CallToolResult } from "@modelcontextprotocol/sdk/types.js";
import { z } from "zod";
import { ApiError, isValidTaskId, type ApiClient } from "./apiClient.js";

const resourcesSchema = z.object({
  cpu: z.number().int().positive().optional(),
  memory_mib: z.number().int().positive().optional(),
  timeout_seconds: z.number().int().positive().optional(),
});

const startTaskSchema = z.object({
  prompt: z.string().min(1),
  repository: z.string().optional(),
  research_repository: z.string().optional(),
  pull_request: z.number().int().positive().max(1000000000).optional(),
  publication: z.object({ mode: z.enum(["create_draft_pr", "create_pr"]) }).optional(),
  model: z.string().optional(),
  resources: resourcesSchema.optional(),
});

const getStatusSchema = z.object({
  task_id: z.string().min(1).max(128),
});

const listSessionsSchema = z.object({
  limit: z.number().int().min(1).max(100).optional(),
  cursor: z.string().min(1).max(128).optional(),
});

const getSessionSchema = z.object({
  session_id: z.string().min(1).max(128),
});

const resumeTaskSchema = z.object({
  task_id: z
    .string()
    .min(1)
    .max(128)
    .refine(isValidTaskId, "invalid task_id"),
});

const taskIdSchema = z.object({
  task_id: z
    .string()
    .min(1)
    .max(128)
    .refine(isValidTaskId, "invalid task_id"),
});

function success(value: unknown): CallToolResult {
  return {
    content: [{ type: "text", text: JSON.stringify(value, null, 2) }],
  };
}

function failure(error: unknown): CallToolResult {
  const message = error instanceof ApiError ? `${error.code}: ${error.message}` : "home-agents request failed";
  return {
    isError: true,
    content: [{ type: "text", text: message }],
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
        return success(await api.startTask(input));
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
        return success(await api.getStatus(task_id));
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
        return success(await api.resumeTask(task_id));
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
        return success(await api.listSessions(input));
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
        return success(await api.getSession(session_id));
      } catch (error) {
        return failure(error);
      }
    },
  );

  return server;
}
