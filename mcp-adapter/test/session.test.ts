import assert from "node:assert/strict";
import type { AddressInfo } from "node:net";
import test from "node:test";
import { createApiClient } from "../src/apiClient.js";
import { closeAdapterSessions, createAdapterApp } from "../src/app.js";
import type { AdapterConfig } from "../src/config.js";

test("limits concurrent sessions and removes expired sessions", async () => {
  const config: AdapterConfig = {
    apiUrl: "http://127.0.0.1:8080",
    apiTimeoutMs: 1000,
  startTimeoutMs: 1000,
    clientLabel: "session-test",
    host: "127.0.0.1",
    port: 8090,
    allowedHosts: [],
    sessionTtlMs: 50,
    maxSessions: 1,
  maxBodyBytes: 16 * 1024 * 1024,
  };
  const api = createApiClient(config, (async () => new Response("{}")) as typeof fetch);
  const app = createAdapterApp(config, api);
  const server = app.listen(0, "127.0.0.1");
  await new Promise<void>((resolve) => server.once("listening", resolve));
  const url = `http://127.0.0.1:${(server.address() as AddressInfo).port}/mcp`;
  const headers = {
    "Content-Type": "application/json",
    Accept: "application/json, text/event-stream",
  };
  const initialize = () =>
    fetch(url, {
      method: "POST",
      headers,
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "initialize",
        params: {
          protocolVersion: "2025-03-26",
          capabilities: {},
          clientInfo: { name: "session-test", version: "0.1.0" },
        },
      }),
    });

  try {
    const responses = await Promise.all([initialize(), initialize()]);
    const statuses = responses.map((response) => response.status).sort();
    assert.deepEqual(statuses, [200, 503]);
    const successful = responses.find((response) => response.status === 200);
    assert.ok(successful);
    const sessionId = successful.headers.get("mcp-session-id");
    assert.ok(sessionId);
    await successful.text();
    const limited = responses.find((response) => response.status === 503);
    assert.ok(limited);
    assert.equal((await limited.json() as { error: string }).error, "session_limit_reached");

    await new Promise((resolve) => setTimeout(resolve, 120));
    const expired = await fetch(url, {
      method: "POST",
      headers: { ...headers, "mcp-session-id": sessionId },
      body: JSON.stringify({ jsonrpc: "2.0", id: 2, method: "tools/list", params: {} }),
    });
    assert.equal(expired.status, 400);

    const reused = await initialize();
    assert.equal(reused.status, 200);
    assert.ok(reused.headers.get("mcp-session-id"));
    await reused.text();
  } finally {
    try {
      await closeAdapterSessions(app);
    } finally {
      await new Promise<void>((resolve, reject) => server.close((error) => (error ? reject(error) : resolve())));
    }
  }
});
