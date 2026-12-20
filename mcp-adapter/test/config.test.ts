import assert from "node:assert/strict";
import test from "node:test";
import { createApiClient, ApiError } from "../src/apiClient.js";
import { loadConfig } from "../src/config.js";

test("loads defaults and validates the client label", () => {
  const config = loadConfig({});
  assert.equal(config.clientLabel, "mcp-adapter");
  assert.equal(config.host, "127.0.0.1");
  assert.equal(config.port, 8090);
  assert.equal(config.apiTimeoutMs, 10000);
  assert.equal(config.startTimeoutMs, 180000);
  assert.deepEqual(config.allowedHosts, []);
  assert.deepEqual(loadConfig({ HOME_AGENTS_MCP_ALLOWED_HOSTS: "192.168.1.201:18090, mcp.example" }).allowedHosts, ["192.168.1.201", "mcp.example"]);
  assert.throws(() => loadConfig({ HOME_AGENTS_MCP_ALLOWED_HOSTS: "bad\nhost" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_MCP_HOST: "0.0.0.0" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_MCP_HOST: "0.0.0.0", HOME_AGENTS_MCP_ALLOWED_HOSTS: " , " }));
  assert.deepEqual(loadConfig({ HOME_AGENTS_MCP_HOST: "0.0.0.0", HOME_AGENTS_MCP_ALLOWED_HOSTS: "home-agents.test" }).allowedHosts, ["home-agents.test"]);
  assert.throws(() => loadConfig({ HOME_AGENTS_CLIENT_LABEL: "x".repeat(65) }));
  assert.throws(() => loadConfig({ HOME_AGENTS_CLIENT_LABEL: "bad\nlabel" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_CLIENT_LABEL: "" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_MCP_PORT: "0" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_MCP_PORT: "65536" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_API_TIMEOUT_MS: "2147483648" }));
  assert.throws(() => loadConfig({ HOME_AGENTS_START_TIMEOUT_MS: "2147483648" }));
  assert.equal(loadConfig({ HOME_AGENTS_MCP_SESSION_TTL_MS: "2592000000" }).sessionTtlMs, 2592000000);
  assert.equal(loadConfig({ HOME_AGENTS_MCP_PORT: "65535" }).port, 65535);
});

test("loads optional Cloudflare Access JWT verification configuration", () => {
  assert.equal(loadConfig({}).accessJwt, undefined);
  assert.deepEqual(
    loadConfig({
      HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "https://team.cloudflareaccess.com/",
      HOME_AGENTS_MCP_ACCESS_AUD: "aud-123",
    }).accessJwt,
    {
      teamDomain: "https://team.cloudflareaccess.com",
      audience: "aud-123",
      certsUrl: "https://team.cloudflareaccess.com/cdn-cgi/access/certs",
    },
  );
  assert.deepEqual(
    loadConfig({
      HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "team.cloudflareaccess.com",
      HOME_AGENTS_MCP_ACCESS_AUD: "aud-123",
      HOME_AGENTS_MCP_ACCESS_CERTS_URL: "https://certs.example.test/cdn-cgi/access/certs",
    }).accessJwt,
    {
      teamDomain: "https://team.cloudflareaccess.com",
      audience: "aud-123",
      certsUrl: "https://certs.example.test/cdn-cgi/access/certs",
    },
  );
  for (const env of [
    { HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "https://team.cloudflareaccess.com" },
    { HOME_AGENTS_MCP_ACCESS_AUD: "aud-123" },
    { HOME_AGENTS_MCP_ACCESS_CERTS_URL: "https://certs.example.test/certs" },
    {
      HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "https://team.cloudflareaccess.com",
      HOME_AGENTS_MCP_ACCESS_CERTS_URL: "https://certs.example.test/certs",
    },
    {
      HOME_AGENTS_MCP_ACCESS_AUD: "aud-123",
      HOME_AGENTS_MCP_ACCESS_CERTS_URL: "https://certs.example.test/certs",
    },
  ]) {
    assert.throws(() => loadConfig(env));
  }
  for (const teamDomain of [
    "http://team.cloudflareaccess.com",
    "https://team.cloudflareaccess.com/path",
    "https://team.cloudflareaccess.com?query=1",
    "https://user:pass@team.cloudflareaccess.com",
    "https://team.cloudflareaccess.com#fragment",
    "https://team cloudflareaccess.com",
  ]) {
    assert.throws(() =>
      loadConfig({
        HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: teamDomain,
        HOME_AGENTS_MCP_ACCESS_AUD: "aud-123",
      }),
    );
  }
  for (const certsUrl of [
    "http://team.cloudflareaccess.com/certs",
    "https://user:pass@team.cloudflareaccess.com/certs",
    "https://team.cloudflareaccess.com/certs#fragment",
    "https://team.cloudflareaccess.com/ce rts",
  ]) {
    assert.throws(() =>
      loadConfig({
        HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "https://team.cloudflareaccess.com",
        HOME_AGENTS_MCP_ACCESS_AUD: "aud-123",
        HOME_AGENTS_MCP_ACCESS_CERTS_URL: certsUrl,
      }),
    );
  }
  assert.throws(() =>
    loadConfig({
      HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN: "https://team.cloudflareaccess.com",
      HOME_AGENTS_MCP_ACCESS_AUD: "aud\n123",
    }),
  );
});

test("uses the longer start_task timeout independently of the API timeout", async () => {
  const config = loadConfig({ HOME_AGENTS_API_TIMEOUT_MS: "10", HOME_AGENTS_START_TIMEOUT_MS: "200" });
  const timeoutFetch = ((_url: string | URL | Request, init?: RequestInit) =>
    new Promise<Response>((_resolve, reject) => {
      init?.signal?.addEventListener("abort", () => reject(new Error("aborted")));
    })) as typeof fetch;
  const api = createApiClient(config, timeoutFetch);
  const started = Date.now();
  await assert.rejects(api.startTask({ prompt: "hello" }), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "api_timeout");
    return true;
  });
  assert.ok(Date.now() - started >= 150, "start_task used the shorter API timeout");
});

test("reports an unknown start result on timeout", async () => {
  const config = loadConfig({ HOME_AGENTS_API_TIMEOUT_MS: "10", HOME_AGENTS_START_TIMEOUT_MS: "10" });
  const timeoutFetch = ((_url: string | URL | Request, init?: RequestInit) =>
    new Promise<Response>((_resolve, reject) => {
      init?.signal?.addEventListener("abort", () => reject(new Error("aborted")));
    })) as typeof fetch;
  const api = createApiClient(config, timeoutFetch);
  await assert.rejects(api.startTask({ prompt: "hello" }), (error: unknown) => {
    assert.ok(error instanceof ApiError);
    assert.equal(error.code, "api_timeout");
    assert.match(error.message, /start may have succeeded/);
    return true;
  });
});
