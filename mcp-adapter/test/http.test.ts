import assert from "node:assert/strict";
import type { AddressInfo } from "node:net";
import test from "node:test";
import { Client } from "@modelcontextprotocol/sdk/client/index.js";
import { StreamableHTTPClientTransport } from "@modelcontextprotocol/sdk/client/streamableHttp.js";
import { createApiClient } from "../src/apiClient.js";
import { closeAdapterSessions, createAdapterApp, failTransportResponse } from "../src/app.js";
import type { AdapterConfig } from "../src/config.js";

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
  maxBodyBytes: 16 * 1024 * 1024,
};

test("serves MCP over Streamable HTTP", async () => {
  const api = createApiClient(config, (async () =>
    new Response(JSON.stringify({ task_id: "task-1" }), {
      status: 202,
      headers: { "Content-Type": "application/json" },
    })) as typeof fetch);
  const app = createAdapterApp(config, api);
  const server = app.listen(0, "127.0.0.1");
  await new Promise<void>((resolve) => server.once("listening", resolve));
  const port = (server.address() as AddressInfo).port;
  const transport = new StreamableHTTPClientTransport(new URL(`http://127.0.0.1:${port}/mcp`));
  const client = new Client({ name: "http-test", version: "0.1.0" });

  try {
    await client.connect(transport);
    const result = await client.callTool({
      name: "start_task",
      arguments: { prompt: "hello" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), { task_id: "task-1" });
  } finally {
    try {
      await client.close();
    } finally {
      try {
        await transport.close();
      } finally {
        try {
          await closeAdapterSessions(app);
        } finally {
          await new Promise<void>((resolve, reject) => server.close((error) => (error ? reject(error) : resolve())));
        }
      }
    }
  }
});

test("fails transport responses before and after headers", () => {
  let status = 0;
  let destroyed = false;
  const response = {
    headersSent: false,
    writableEnded: false,
    destroyed: false,
    status(code: number) {
      status = code;
      return { json: () => undefined };
    },
    destroy() {
      destroyed = true;
    },
  };
  failTransportResponse(response);
  assert.equal(status, 500);
  assert.equal(destroyed, false);

  response.headersSent = true;
  failTransportResponse(response);
  assert.equal(destroyed, true);

  response.writableEnded = true;
  response.destroyed = false;
  destroyed = false;
  failTransportResponse(response);
  assert.equal(destroyed, false);
});

test("keeps a session alive while a request is in flight beyond the TTL", async () => {
  const shortTtlConfig: AdapterConfig = { ...config, sessionTtlMs: 50 };
  const api = createApiClient(shortTtlConfig, (async () => {
    await new Promise((resolve) => setTimeout(resolve, 150));
    return new Response(JSON.stringify({ task_id: "task-1", state: "running" }), {
      status: 200,
      headers: { "Content-Type": "application/json" },
    });
  }) as typeof fetch);
  const app = createAdapterApp(shortTtlConfig, api);
  const server = app.listen(0, "127.0.0.1");
  await new Promise<void>((resolve) => server.once("listening", resolve));
  const port = (server.address() as AddressInfo).port;
  const transport = new StreamableHTTPClientTransport(new URL(`http://127.0.0.1:${port}/mcp`));
  const client = new Client({ name: "ttl-test", version: "0.1.0" });

  try {
    await client.connect(transport);
    const result = await client.callTool({
      name: "get_status",
      arguments: { task_id: "task-1" },
    });
    assert.equal(result.isError, undefined);
    const content = result.content as Array<{ type: string; text: string }>;
    assert.deepEqual(JSON.parse(content[0].text), { task_id: "task-1", state: "running" });
  } finally {
    try {
      await client.close();
    } finally {
      try {
        await transport.close();
      } finally {
        try {
          await closeAdapterSessions(app);
        } finally {
          await new Promise<void>((resolve, reject) => server.close((error) => (error ? reject(error) : resolve())));
        }
      }
    }
  }
});
