import assert from "node:assert/strict";
import test from "node:test";
import { Client } from "@modelcontextprotocol/sdk/client/index.js";
import { InMemoryTransport } from "@modelcontextprotocol/sdk/inMemory.js";
import { ApiError, createApiClient, type ApiClient } from "../src/apiClient.js";
import type { AdapterConfig } from "../src/config.js";
import { createMcpServer } from "../src/mcpServer.js";

const config: AdapterConfig = {
  apiUrl: "http://127.0.0.1:8080",
  apiTimeoutMs: 1000,
  startTimeoutMs: 1000,
  clientLabel: "test-client",
  host: "127.0.0.1",
  port: 8090,
  allowedHosts: [],
  sessionTtlMs: 300000,
  maxSessions: 100,
};

function fakeApi(overrides: Partial<ApiClient> = {}): ApiClient {
  return {
    async startTask(input) {
      return { task_id: `task-${input.prompt.length}` };
    },
    async getStatus(taskId) {
      return { task_id: taskId, state: "running" };
    },
    async resumeTask(taskId) {
      return { task_id: taskId, attempt_id: "attempt-2", state: "queued" };
    },
    async listSessions(input) {
      return { items: [], next_cursor: null, input };
    },
    async getSession(sessionId) {
      return { session: { task_id: sessionId }, attempts: [], changed_files: [], log_cursor: "0" };
    },
    async requestPublication(taskId) {
      return { operation_id: `publication-${taskId}-1`, state: "commit_pending" };
    },
    async getPublicationStatus(taskId, operationId) {
      return { task_id: taskId, operation_id: operationId, state: "snapshot_ready" };
    },
    async getPullRequestCi(taskId) {
      return { task_id: taskId, head_sha: "b".repeat(40), complete: true, state: "success" };
    },
    async requestPullRequestMerge(taskId, mergeMethod) {
      return { operation_id: `merge-${taskId}-1`, state: "awaiting_approval", merge_method: mergeMethod ?? "merge" };
    },
    async getPullRequestMergeStatus(taskId, operationId) {
      return { task_id: taskId, operation_id: operationId, state: "awaiting_approval" };
    },
    async requestPullRequestUpdate(taskId) {
      return { operation_id: `update-${taskId}-1`, state: "awaiting_approval" };
    },
    async getPullRequestUpdateStatus(taskId, operationId) {
      return { task_id: taskId, operation_id: operationId, state: "awaiting_approval" };
    },
    ...overrides,
  };
}

async function withMcpClient(api: ApiClient, action: (client: Client) => Promise<void>): Promise<void> {
  const [clientTransport, serverTransport] = InMemoryTransport.createLinkedPair();
  const server = createMcpServer(api);
  const client = new Client({ name: "test-client", version: "0.1.0" });
  await server.connect(serverTransport);
  await client.connect(clientTransport);
  try {
    await action(client);
  } finally {
    await client.close();
    await server.close();
  }
}

test("exposes the task and session tools", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.listTools();
    assert.deepEqual(
      result.tools.map((tool) => tool.name).sort(),
      ["get_publication_status", "get_pull_request_ci", "get_pull_request_merge_status", "get_pull_request_update_status", "get_session", "get_status", "list_sessions", "request_publication", "request_pull_request_merge", "request_pull_request_update", "resume_task", "start_task"],
    );
  });
});

test("gets pull request CI evidence for a task", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.callTool({
      name: "get_pull_request_ci",
      arguments: { task_id: "task-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), {
      task_id: "task-1",
      head_sha: "b".repeat(40),
      complete: true,
      state: "success",
    });
  });
});

test("starts a task and returns its ID", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.callTool({
      name: "start_task",
      arguments: { prompt: "fix tests", model: "test/model" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    const text = content[0];
    assert.equal(text.type, "text");
    assert.deepEqual(JSON.parse(text.text), { task_id: "task-9" });
  });
});

test("resumes a task and returns its new attempt", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.callTool({
      name: "resume_task",
      arguments: { task_id: "task-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), {
      task_id: "task-1",
      attempt_id: "attempt-2",
      state: "queued",
    });
  });
});

test("lists sessions with pagination input", async () => {
  let received: unknown;
  const api = fakeApi({
    async listSessions(input) {
      received = input;
      return { items: [], next_cursor: null };
    },
  });
  await withMcpClient(api, async (client) => {
    const result = await client.callTool({
      name: "list_sessions",
      arguments: { limit: 10, cursor: "task-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), {
      items: [],
      next_cursor: null,
    });
    assert.deepEqual(received, { limit: 10, cursor: "task-1" });
  });
});

test("gets a session by ID", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.callTool({
      name: "get_session",
      arguments: { session_id: "task-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.equal(JSON.parse(content[0].text).session.task_id, "task-1");
  });
});

test("preserves session projections over MCP", async () => {
  const detail = {
    session: { task_id: "task-1", state: "succeeded", prompt: "fix tests" },
    attempts: [{ attempt_id: "attempt-1", state: "succeeded" }],
    changed_files: ["src/example.ts"],
    log_cursor: "12",
  };
  const list = { items: [{ task_id: "task-1", state: "succeeded" }], next_cursor: null };
  const api = fakeApi({
    async getSession() {
      return detail;
    },
    async listSessions() {
      return list;
    },
  });
  await withMcpClient(api, async (client) => {
    const sessionResult = await client.callTool({ name: "get_session", arguments: { session_id: "task-1" } });
    const sessionContent = sessionResult.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(sessionContent[0].text), detail);
    const listResult = await client.callTool({ name: "list_sessions", arguments: {} });
    const listContent = listResult.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(listContent[0].text), list);
  });
});

test("gets publication status by task and operation ID", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const result = await client.callTool({
      name: "get_publication_status",
      arguments: { task_id: "task-1", operation_id: "publication-task-1-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), {
      task_id: "task-1",
      operation_id: "publication-task-1-1",
      state: "snapshot_ready",
    });
  });
});

test("rejects invalid tool input", async () => {
  await withMcpClient(fakeApi(), async (client) => {
    const missingPrompt = await client.callTool({ name: "start_task", arguments: {} });
    assert.equal(missingPrompt.isError, true);
    const emptyTaskId = await client.callTool({ name: "get_status", arguments: { task_id: "" } });
    assert.equal(emptyTaskId.isError, true);
    const dotTaskId = await client.callTool({ name: "get_status", arguments: { task_id: ".." } });
    assert.equal(dotTaskId.isError, true);
    const invalidLimit = await client.callTool({ name: "list_sessions", arguments: { limit: 0 } });
    assert.equal(invalidLimit.isError, true);
    const dotCursor = await client.callTool({ name: "list_sessions", arguments: { cursor: ".." } });
    assert.equal(dotCursor.isError, true);
    const emptySessionId = await client.callTool({ name: "get_session", arguments: { session_id: "" } });
    assert.equal(emptySessionId.isError, true);
    const dotSessionId = await client.callTool({ name: "get_session", arguments: { session_id: ".." } });
    assert.equal(dotSessionId.isError, true);
    const emptyResumeId = await client.callTool({ name: "resume_task", arguments: { task_id: "" } });
    assert.equal(emptyResumeId.isError, true);
    const dotResumeId = await client.callTool({ name: "resume_task", arguments: { task_id: ".." } });
    assert.equal(dotResumeId.isError, true);
    const surrogateResumeId = await client.callTool({ name: "resume_task", arguments: { task_id: "\uD800" } });
    assert.equal(surrogateResumeId.isError, true);
    const missingOperationId = await client.callTool({ name: "get_publication_status", arguments: { task_id: "task-1" } });
    assert.equal(missingOperationId.isError, true);
    const dotOperationId = await client.callTool({
      name: "get_publication_status",
      arguments: { task_id: "task-1", operation_id: ".." },
    });
    assert.equal(dotOperationId.isError, true);
    const oversizedPrompt = await client.callTool({
      name: "start_task",
      arguments: { prompt: "x".repeat(131073) },
    });
    assert.equal(oversizedPrompt.isError, true);
    const oversizedRepository = await client.callTool({
      name: "start_task",
      arguments: { prompt: "hello", repository: "x".repeat(2049) },
    });
    assert.equal(oversizedRepository.isError, true);
    const oversizedModel = await client.callTool({
      name: "start_task",
      arguments: { prompt: "hello", model: "x".repeat(129) },
    });
    assert.equal(oversizedModel.isError, true);
    for (const resource of ["cpu", "memory_mib", "timeout_seconds"]) {
      const oversizedResource = await client.callTool({
        name: "start_task",
        arguments: { prompt: "hello", resources: { [resource]: 86401 } },
      });
      assert.equal(oversizedResource.isError, true);
    }
  });
});

test("returns session errors without HTTP details", async () => {
  const api = fakeApi({
    async getSession() {
      throw new ApiError("session_not_found", "session not found", 404);
    },
  });
  await withMcpClient(api, async (client) => {
    const result = await client.callTool({
      name: "get_session",
      arguments: { session_id: "task-missing" },
    });
    assert.equal(result.isError, true);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.match(content[0].text, /session_not_found/);
    assert.doesNotMatch(content[0].text, /404/);
  });
});

test("returns MCP tool errors without HTTP details", async () => {
  const api = fakeApi({
    async getStatus() {
      throw new ApiError("task_not_found", "task not found", 404);
    },
  });
  await withMcpClient(api, async (client) => {
    const result = await client.callTool({
      name: "get_status",
      arguments: { task_id: "task-missing" },
    });
    assert.equal(result.isError, true);
    const content = result.content as Array<{ type: string; text: string }>;
    const text = content[0];
    assert.equal(text.type, "text");
    assert.match(text.text, /task_not_found/);
    assert.doesNotMatch(text.text, /404/);
  });
});

test("returns start_task errors without HTTP details", async () => {
  const api = fakeApi({
    async startTask() {
      throw new ApiError("invalid_request", "prompt is invalid", 400);
    },
  });
  await withMcpClient(api, async (client) => {
    const result = await client.callTool({
      name: "start_task",
      arguments: { prompt: "hello" },
    });
    assert.equal(result.isError, true);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.match(content[0].text, /invalid_request/);
    assert.doesNotMatch(content[0].text, /400/);
  });
});

test("sends the client label and maps API errors", async () => {
  const requests: Array<{ url: string; init: RequestInit }> = [];
  const fakeFetch = (async (url: string | URL | Request, init?: RequestInit) => {
    requests.push({ url: String(url), init: init ?? {} });
    return new Response(JSON.stringify({ task_id: "task-1" }), {
      status: 202,
      headers: { "Content-Type": "application/json" },
    });
  }) as typeof fetch;
  const api = createApiClient(config, fakeFetch);
  assert.deepEqual(await api.startTask({ prompt: "hello" }), { task_id: "task-1" });
  assert.equal(requests[0].url, "http://127.0.0.1:8080/v1/tasks");
  assert.equal(new Headers(requests[0].init.headers).get("X-Home-Agents-Client"), "test-client");
  assert.deepEqual(JSON.parse(String(requests[0].init.body)), { prompt: "hello" });

  const errorFetch = (async () =>
    new Response(JSON.stringify({ error: { code: "task_not_found", message: "task not found" } }), {
      status: 404,
      headers: { "Content-Type": "application/json" },
    })) as typeof fetch;
  const errorApi = createApiClient(config, errorFetch);
  await assert.rejects(errorApi.getStatus("task-missing"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "task_not_found");
    assert.equal(error.status, 404);
    return true;
  });
});

test("requests resume with a task ID", async () => {
  const requests: string[] = [];
  const fakeFetch = (async (url: string | URL | Request) => {
    requests.push(String(url));
    return new Response(JSON.stringify({ task_id: "task-1", attempt_id: "attempt-2", state: "queued" }), {
      status: 202,
      headers: { "Content-Type": "application/json" },
    });
  }) as typeof fetch;
  const api = createApiClient(config, fakeFetch);
  assert.deepEqual(await api.resumeTask("task-1"), {
    task_id: "task-1",
    attempt_id: "attempt-2",
    state: "queued",
  });
  assert.deepEqual(requests, ["http://127.0.0.1:8080/v1/tasks/task-1/resume"]);
});

test("rejects mismatched resume responses and dot-segment IDs", async () => {
  const mismatched = createApiClient(
    config,
    (async () =>
      new Response(JSON.stringify({ task_id: "task-other", attempt_id: "attempt-2", state: "queued" }), {
        status: 202,
        headers: { "Content-Type": "application/json" },
      })) as typeof fetch,
  );
  await assert.rejects(mismatched.resumeTask("task-1"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "invalid_response");
    return true;
  });

  let called = false;
  const dot = createApiClient(
    config,
    (async () => {
      called = true;
      return new Response("{}", { status: 202 });
    }) as typeof fetch,
  );
  await assert.rejects(dot.resumeTask(".."), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "invalid_request");
    return true;
  });
  await assert.rejects(dot.resumeTask("task/1"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "invalid_request");
    return true;
  });
  await assert.rejects(dot.resumeTask("\uD800"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "invalid_request");
    return true;
  });
  assert.equal(called, false);
});

test("requests publication status with validated IDs", async () => {
  const requests: string[] = [];
  const fakeFetch = (async (url: string | URL | Request) => {
    requests.push(String(url));
    return new Response(JSON.stringify({ operation_id: "publication-task-1-1", state: "snapshot_ready" }), {
      status: 200,
      headers: { "Content-Type": "application/json" },
    });
  }) as typeof fetch;
  const api = createApiClient(config, fakeFetch);
  assert.deepEqual(await api.getPublicationStatus("task-1", "publication-task-1-1"), {
    operation_id: "publication-task-1-1",
    state: "snapshot_ready",
  });
  assert.deepEqual(requests, ["http://127.0.0.1:8080/v1/tasks/task-1/publications/publication-task-1-1"]);
});

test("requests sessions with pagination and validated IDs", async () => {
  const requests: string[] = [];
  const fakeFetch = (async (url: string | URL | Request) => {
    requests.push(String(url));
    return new Response("{}", { status: 200, headers: { "Content-Type": "application/json" } });
  }) as typeof fetch;
  const api = createApiClient(config, fakeFetch);
  await api.listSessions({ limit: 10, cursor: "task-1" });
  await api.listSessions({});
  await api.getSession("task-1");
  assert.deepEqual(requests, [
    "http://127.0.0.1:8080/v1/sessions?limit=10&cursor=task-1",
    "http://127.0.0.1:8080/v1/sessions",
    "http://127.0.0.1:8080/v1/sessions/task-1",
  ]);
});

test("maps network failures to a generic API error", async () => {
  const failingFetch = (async () => {
    throw new Error("connection refused");
  }) as typeof fetch;
  const api = createApiClient(config, failingFetch);
  await assert.rejects(api.getStatus("task-1"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "api_unavailable");
    assert.doesNotMatch(error.message, /connection refused/);
    return true;
  });
});

test("rejects invalid IDs before calling fetch in the API client", async () => {
  let called = false;
  const api = createApiClient(
    config,
    (async () => {
      called = true;
      return new Response("{}", { status: 200, headers: { "Content-Type": "application/json" } });
    }) as typeof fetch,
  );
  for (const operation of [
    () => api.getStatus(".."),
    () => api.getSession("task/1"),
    () => api.listSessions({ cursor: ".." }),
    () => api.getPublicationStatus("task-1", ".."),
    () => api.getPublicationStatus("task-1", "publication/task-1-1"),
    () => api.getPullRequestMergeStatus("task-1", "a".repeat(257)),
    () => api.getPullRequestUpdateStatus("task-1", "bad id"),
  ]) {
    await assert.rejects(operation(), (error: unknown) => {
      assert.ok(error instanceof ApiError);
      assert.equal(error.code, "invalid_request");
      return true;
    });
  }
  assert.equal(called, false);
});

test("allowlists backend error codes and replaces backend messages", async () => {
  const secret = "/home/operator/private/internal/path";
  const knownApi = createApiClient(
    config,
    (async () =>
      new Response(JSON.stringify({ error: { code: "task_not_found", message: secret } }), {
        status: 404,
        headers: { "Content-Type": "application/json" },
      })) as typeof fetch,
  );
  await assert.rejects(knownApi.getStatus("task-missing"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "task_not_found");
    assert.equal(error.status, 404);
    assert.doesNotMatch(error.message, /private|internal\/path/);
    return true;
  });

  const unknownApi = createApiClient(
    config,
    (async () =>
      new Response(JSON.stringify({ error: { code: "secret_debug_code", message: secret } }), {
        status: 500,
        headers: { "Content-Type": "application/json" },
      })) as typeof fetch,
  );
  await assert.rejects(unknownApi.getStatus("task-1"), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "http_error");
    assert.equal(error.status, 500);
    assert.doesNotMatch(error.message, /secret_debug_code|private|internal\/path/);
    return true;
  });
});

test("does not expose backend error messages over MCP", async () => {
  const api = fakeApi({
    async getStatus() {
      throw new ApiError("task_not_found", "/home/operator/private/path", 404);
    },
  });
  await withMcpClient(api, async (client) => {
    const result = await client.callTool({ name: "get_status", arguments: { task_id: "task-1" } });
    assert.equal(result.isError, true);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.match(content[0].text, /^task_not_found: task not found$/);
    assert.doesNotMatch(content[0].text, /private/);
  });
});

test("projects success responses to documented fields", async () => {
  const api = fakeApi({
    async startTask() {
      return { task_id: "task-1", future_secret: "do not expose" } as { task_id: string };
    },
    async getStatus(taskId) {
      return {
        task_id: taskId,
        state: "running",
        client: { label: "test", internal: "hidden" },
        future_secret: "do not expose",
      };
    },
    async getPullRequestCi(taskId) {
      return {
        task_id: taskId,
        head_sha: "b".repeat(40),
        complete: true,
        state: "success",
        check_runs: [{ id: 1, name: "ci", status: "completed", future_secret: "hidden" }],
        future_secret: "do not expose",
      };
    },
  });
  await withMcpClient(api, async (client) => {
    const start = await client.callTool({ name: "start_task", arguments: { prompt: "hello" } });
    assert.deepEqual(JSON.parse((start.content as Array<{ text: string }>)[0].text), { task_id: "task-1" });

    const status = await client.callTool({ name: "get_status", arguments: { task_id: "task-1" } });
    assert.deepEqual(JSON.parse((status.content as Array<{ text: string }>)[0].text), {
      task_id: "task-1",
      state: "running",
      client: { label: "test" },
    });

    const ci = await client.callTool({ name: "get_pull_request_ci", arguments: { task_id: "task-1" } });
    assert.deepEqual(JSON.parse((ci.content as Array<{ text: string }>)[0].text), {
      task_id: "task-1",
      head_sha: "b".repeat(40),
      complete: true,
      state: "success",
      check_runs: [{ id: 1, name: "ci", status: "completed" }],
    });
  });
});
