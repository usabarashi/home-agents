import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import http from "node:http";
import net from "node:net";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { after, before, test } from "node:test";
import { apiConnectionHostname, createInspectorServer, readConfig } from "./dev-server.mjs";

const require = createRequire(import.meta.url);
const { createFaviconUpdater } = require("./favicon.js");

let upstream;
let upstreamBase;
let redirectTarget;
let redirectRequests = 0;
let inspector;
let inspectorBase;
const upstreamRequests = [];

function rawRequest(port, path, headers = {}, method = "GET") {
  return new Promise((resolve, reject) => {
    const request = http.request({ host: "127.0.0.1", port, path, method, headers }, (response) => {
      response.resume();
      response.on("end", () => resolve(response.statusCode));
    });
    request.on("error", reject);
    request.end();
  });
}

before(async () => {
  redirectTarget = http.createServer((_request, response) => {
    redirectRequests += 1;
    response.writeHead(200, { "content-type": "text/plain" });
    response.end("unexpected redirect target");
  });
  await new Promise((resolve) => redirectTarget.listen(0, "127.0.0.1", resolve));

  upstream = http.createServer((request, response) => {
    if (request.method === "PUT" && request.url === "/v1/tasks/task-ok/file") {
      const chunks = [];
      request.on("data", (chunk) => chunks.push(chunk));
      request.on("end", () => {
        upstreamRequests.push({
          method: request.method,
          url: request.url,
          host: request.headers.host,
          contentLength: request.headers["content-length"],
          contentType: request.headers["content-type"],
          client: request.headers["x-home-agents-client"],
          origin: request.headers.origin,
          body: JSON.parse(Buffer.concat(chunks).toString("utf8")),
        });
        response.writeHead(200, { "content-type": "application/json" });
        response.end(JSON.stringify({ path: "src/Main.elm", size: 12 }));
      });
      return;
    }
    if (request.method === "POST" && (request.url === "/v1/tasks" || request.url === "/v1/tasks/task-ok/messages")) {
      const chunks = [];
      request.on("data", (chunk) => chunks.push(chunk));
      request.on("end", () => {
        upstreamRequests.push({
          method: request.method,
          url: request.url,
          host: request.headers.host,
          contentLength: request.headers["content-length"],
          contentType: request.headers["content-type"],
          client: request.headers["x-home-agents-client"],
          origin: request.headers.origin,
          body: JSON.parse(Buffer.concat(chunks).toString("utf8")),
        });
        response.writeHead(202, { "content-type": "application/json" });
        response.end(JSON.stringify(request.url === "/v1/tasks" ? { task_id: "task-new" } : { task_id: "task-ok", attempt_id: "attempt-three", state: "queued" }));
      });
      return;
    }
    upstreamRequests.push({
      method: request.method,
      url: request.url,
      host: request.headers.host,
      ...(request.url.endsWith("/cancel")
        ? { contentLength: request.headers["content-length"], origin: request.headers.origin }
        : {}),
      ...(request.url.endsWith("/resume")
        ? {
            contentLength: request.headers["content-length"],
            client: request.headers["x-home-agents-client"],
            origin: request.headers.origin,
          }
        : {}),
    });
    if (request.url === "/v1/tasks/task-ok/cancel" && request.method === "POST") {
      response.writeHead(202, { "content-type": "application/json" });
      response.end(JSON.stringify({ task_id: "task-ok", attempt_id: "attempt-one", state: "cancelling" }));
      return;
    }
    if ((request.url === "/v1/tasks/task-ok/attachments/att_html_404" || request.url === "/v1/tasks/task-ok/attachments/att_html_500") && request.method === "GET") {
      response.writeHead(request.url.endsWith("_404") ? 404 : 500, { "content-type": "text/html" });
      response.end("<html>error</html>");
      return;
    }
    if (request.url === "/v1/tasks/task-ok/attachments/att_html" && request.method === "GET") {
      response.writeHead(200, { "content-type": "text/html" });
      response.end("<script>bad</script>");
      return;
    }
    if (request.url === "/v1/tasks/task-ok/attachments/att_attempt-one_0" && request.method === "GET") {
      response.writeHead(200, { "content-type": "image/png" });
      response.end(Buffer.from([137, 80, 78, 71]));
      return;
    }
    if (request.url === "/v1/tasks/task-ok/resume" && request.method === "POST") {
      response.writeHead(202, { "content-type": "application/json" });
      response.end(JSON.stringify({ task_id: "task-ok", attempt_id: "attempt-two", state: "queued" }));
      return;
    }
    if (request.url.startsWith("/v1/sessions?")) {
      response.writeHead(200, { "content-type": "application/json" });
      response.end(JSON.stringify({ items: [], next_cursor: "task-next" }));
      return;
    }
    if (request.url === "/v1/sessions/task-missing") {
      response.writeHead(404, { "content-type": "application/json" });
      response.end(JSON.stringify({ error: { code: "session_not_found", message: "session not found" } }));
      return;
    }
    if (request.url === "/v1/sessions/task-redirect") {
      response.writeHead(302, { location: `http://127.0.0.1:${redirectTarget.address().port}/target` });
      response.end();
      return;
    }
    if (request.url === "/v1/sessions/task-html") {
      response.writeHead(200, { "content-type": "text/html" });
      response.end("<html><body>unexpected html</body></html>");
      return;
    }
    response.writeHead(200, { "content-type": "application/json" });
    response.end(JSON.stringify({ task_id: "task-ok" }));
  });
  await new Promise((resolve) => upstream.listen(0, "127.0.0.1", resolve));
  upstreamBase = new URL(`http://127.0.0.1:${upstream.address().port}`);

  inspector = createInspectorServer({ apiBase: upstreamBase });
  await new Promise((resolve) => inspector.listen(0, "127.0.0.1", resolve));
  inspectorBase = `http://127.0.0.1:${inspector.address().port}`;
});

after(async () => {
  await new Promise((resolve) => inspector.close(resolve));
  await new Promise((resolve) => upstream.close(resolve));
  await new Promise((resolve) => redirectTarget.close(resolve));
});

test("forwards one validated session detail read", async () => {
  const response = await fetch(`${inspectorBase}/api/v1/sessions/task-ok`);

  assert.equal(response.status, 200);
  assert.equal(await response.json().then((body) => body.task_id), "task-ok");
  assert.deepEqual(upstreamRequests, [
    {
      method: "GET",
      url: "/v1/sessions/task-ok",
      host: `127.0.0.1:${upstream.address().port}`,
    },
  ]);
});

test("forwards a validated session list read", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/sessions?limit=50&cursor=task-ok`);

  assert.equal(response.status, 200);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].url, "/v1/sessions?limit=50&cursor=task-ok");
});

test("rejects a normalized traversal path without contacting upstream", async () => {
  const before = upstreamRequests.length;
  const status = await rawRequest(
    inspector.address().port,
    "/api/not-allowed/../v1/sessions?limit=50",
  );

  assert.equal(status, 404);
  assert.equal(upstreamRequests.length, before);
});

test("rejects invalid session list queries without contacting upstream", async () => {
  const before = upstreamRequests.length;
  for (const path of [
    "/api/v1/sessions?limit=0",
    "/api/v1/sessions?limit=101",
    "/api/v1/sessions?limit=abc",
    "/api/v1/sessions?cursor=..",
    "/api/v1/sessions?limit=50&extra=1",
    "/api/v1/sessions?limit=50&limit=1",
    "/api/v1/sessions?cursor=task-ok&cursor=task-next",
  ]) {
    const response = await fetch(`${inspectorBase}${path}`);
    assert.equal(response.status, 404);
  }
  assert.equal(upstreamRequests.length, before);
});

test("forwards a validated log page", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/logs?limit=100&since=7`);

  assert.equal(response.status, 200);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].url, "/v1/tasks/task-ok/logs?limit=100&since=7");

  const emptyBefore = upstreamRequests.length;
  const empty = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/logs?limit=100&since=0`);
  assert.equal(empty.status, 200);
  assert.equal(upstreamRequests[emptyBefore].url, "/v1/tasks/task-ok/logs?limit=100&since=0");
});

test("rejects invalid log queries and paths without contacting upstream", async () => {
  const before = upstreamRequests.length;
  for (const path of [
    "/api/v1/tasks/task-ok/logs?limit=0",
    "/api/v1/tasks/task-ok/logs?limit=1001",
    "/api/v1/tasks/task-ok/logs?since=-1",
    "/api/v1/tasks/task-ok/logs?since=abc",
    "/api/v1/tasks/task-ok/logs?limit=100&extra=1",
    "/api/v1/tasks/task-ok/logs?limit=100&limit=10",
  ]) {
    const response = await fetch(`${inspectorBase}${path}`);
    assert.equal(response.status, 404);
  }
  const traversalStatus = await rawRequest(inspector.address().port, "/api/v1/tasks/task-ok/../logs");
  assert.equal(traversalStatus, 404);
  assert.equal(upstreamRequests.length, before);
});

test("rejects unrelated API paths without contacting upstream", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok`);

  assert.equal(response.status, 404);
  assert.equal(upstreamRequests.length, before);
});

test("rejects invalid task IDs without contacting upstream", async () => {
  const before = upstreamRequests.length;
  for (const path of ["/api/v1/sessions/..", "/api/v1/sessions/a%2Fb", "/api/v1/sessions/"]) {
    const response = await fetch(`${inspectorBase}${path}`);
    assert.equal(response.status, 404);
  }
  const rawStatus = await rawRequest(inspector.address().port, "/api/v1/sessions/..");
  assert.equal(rawStatus, 404);
  assert.equal(upstreamRequests.length, before);
});

test("keeps an upstream not-found response as not found", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/sessions/task-missing`);

  assert.equal(response.status, 404);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].url, "/v1/sessions/task-missing");
});

test("returns 502 when the upstream drops the connection", async () => {
  const dropping = http.createServer((request) => {
    request.socket.destroy();
  });
  await new Promise((resolve) => dropping.listen(0, "127.0.0.1", resolve));
  const isolated = createInspectorServer({ apiBase: new URL(`http://127.0.0.1:${dropping.address().port}`) });
  await new Promise((resolve) => isolated.listen(0, "127.0.0.1", resolve));
  try {
    const response = await fetch(`http://127.0.0.1:${isolated.address().port}/api/v1/sessions/task-ok`);
    assert.equal(response.status, 502);
  } finally {
    await new Promise((resolve) => isolated.close(resolve));
    await new Promise((resolve) => dropping.close(resolve));
  }
});

test("rejects a non-loopback Host authority before dispatch", async () => {
  const before = upstreamRequests.length;
  const status = await rawRequest(inspector.address().port, "/api/v1/sessions/task-ok", {
    host: "attacker.example:8081",
  });

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("unbrackets IPv6 API connection hostnames", () => {
  assert.equal(apiConnectionHostname(new URL("http://[::1]:8080")), "::1");
  assert.equal(apiConnectionHostname(new URL("http://127.0.0.1:8080")), "127.0.0.1");
});

test("aborts the downstream response when the upstream body is incomplete", async () => {
  const incomplete = http.createServer((_request, response) => {
    response.writeHead(200, { "content-type": "application/json" });
    response.write('{"session":');
    setTimeout(() => response.destroy(), 20);
  });
  await new Promise((resolve) => incomplete.listen(0, "127.0.0.1", resolve));
  const isolated = createInspectorServer({ apiBase: new URL(`http://127.0.0.1:${incomplete.address().port}`) });
  await new Promise((resolve) => isolated.listen(0, "127.0.0.1", resolve));
  try {
    let outcome = "completed";
    try {
      const response = await fetch(`http://127.0.0.1:${isolated.address().port}/api/v1/sessions/task-ok`, {
        signal: AbortSignal.timeout(1000),
      });
      await response.text();
    } catch (error) {
      outcome = error.name === "AbortError" ? "timeout" : "failed";
    }
    assert.equal(outcome, "failed");
  } finally {
    await new Promise((resolve) => isolated.close(resolve));
    await new Promise((resolve) => incomplete.close(resolve));
  }
});

test("rejects malformed static targets and remains available", async () => {
  assert.equal(await rawRequest(inspector.address().port, "//["), 400);

  const response = await fetch(`${inspectorBase}/`);
  assert.equal(response.status, 200);
});

test("adds anti-framing and nosniff headers to every response", async () => {
  for (const path of [
    "/",
    "/styles.css",
    "/api/v1/sessions/task-ok",
    "/api/v1/tasks/task-ok/cancel",
    "/api/unknown",
    "/dev-server.mjs",
    "/dist/missing.js",
  ]) {
    const response = await fetch(`${inspectorBase}${path}`);
    assert.equal(response.headers.get("x-frame-options"), "DENY", path);
    assert.equal(response.headers.get("x-content-type-options"), "nosniff", path);
    assert.equal(response.headers.get("content-security-policy"), "frame-ancestors 'none'", path);
  }
});

test("forces safe JSON content types on attachment error responses", async () => {
  for (const path of ["att_html_404", "att_html_500"]) {
    const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/attachments/${path}`);
    assert.equal(response.status, path.endsWith("404") ? 404 : 500);
    assert.equal(response.headers.get("content-type"), "application/json; charset=utf-8");
    assert.equal(response.headers.get("x-content-type-options"), "nosniff");
  }
});

test("does not serve non-image attachment content types inline", async () => {
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/attachments/att_html`);
  assert.equal(response.status, 200);
  assert.equal(response.headers.get("content-type"), "application/octet-stream");
  assert.equal(response.headers.get("x-content-type-options"), "nosniff");
});

test("proxies attachment bytes with the upstream image media type", async () => {
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/attachments/att_attempt-one_0`);
  assert.equal(response.status, 200);
  assert.equal(response.headers.get("content-type"), "image/png");
  assert.equal(response.headers.get("cache-control"), "no-store");
  assert.deepEqual(new Uint8Array(await response.arrayBuffer()), new Uint8Array([137, 80, 78, 71]));
});

test("forces proxied API responses to JSON instead of trusting upstream content types", async () => {
  const response = await fetch(`${inspectorBase}/api/v1/sessions/task-html`);
  assert.equal(response.status, 200);
  assert.equal(response.headers.get("content-type"), "application/json; charset=utf-8");
  assert.equal(response.headers.get("x-frame-options"), "DENY");
  assert.equal(response.headers.get("x-content-type-options"), "nosniff");
  assert.equal(await response.text(), "<html><body>unexpected html</body></html>");
});

test("restricts static serving to the shell assets and dist files", async () => {
  for (const path of [
    "/dev-server.mjs",
    "/src/Main.elm",
    "/tests/ApiTest.elm",
    "/elm.json",
    "/package.json",
    "/README.md",
    "/dist/../dev-server.mjs",
  ]) {
    const response = await fetch(`${inspectorBase}${path}`);
    assert.equal(response.status, 404, path);
  }
  assert.equal((await fetch(`${inspectorBase}/index.html`)).status, 200);
  assert.equal((await fetch(`${inspectorBase}/styles.css`)).status, 200);
  assert.equal((await fetch(`${inspectorBase}/favicon.js`)).status, 200);
  const favicon = await fetch(`${inspectorBase}/favicon.png`);
  assert.equal(favicon.status, 200);
  assert.equal(favicon.headers.get("content-type"), "image/png");
});

test("does not serve static symlinks that escape the web root", async () => {
  const root = mkdtempSync(join(tmpdir(), "home-agents-web-root-"));
  const outside = mkdtempSync(join(tmpdir(), "home-agents-web-outside-"));
  writeFileSync(join(root, "index.html"), "<div id=\"app\"></div>");
  writeFileSync(join(root, "styles.css"), "body {}");
  writeFileSync(join(root, "dev-server.mjs"), "secret");
  mkdirSync(join(root, "dist"));
  writeFileSync(join(root, "dist", "main.js"), "console.log('ok');");
  writeFileSync(join(outside, "secret.js"), "secret");
  symlinkSync(join(outside, "secret.js"), join(root, "dist", "escape.js"));
  const isolated = createInspectorServer({ apiBase: upstreamBase, root });
  await new Promise((resolve) => isolated.listen(0, "127.0.0.1", resolve));
  const base = `http://127.0.0.1:${isolated.address().port}`;
  try {
    assert.equal((await fetch(`${base}/`)).status, 200);
    assert.equal((await fetch(`${base}/styles.css`)).status, 200);
    assert.equal((await fetch(`${base}/dist/main.js`)).status, 200);
    assert.equal((await fetch(`${base}/dist/escape.js`)).status, 404);
    assert.equal((await fetch(`${base}/dev-server.mjs`)).status, 404);
  } finally {
    await new Promise((resolve) => isolated.close(resolve));
    rmSync(root, { recursive: true, force: true });
    rmSync(outside, { recursive: true, force: true });
  }
});

test("serves the SPA shell for a task URL", async () => {
  const response = await fetch(`${inspectorBase}/tasks/task-ok`);
  assert.equal(response.status, 200);
  assert.match(await response.text(), /<div id="app"><\/div>/);
});

test("serves the SPA shell for an invalid task path so the client can report it", async () => {
  const response = await fetch(`${inspectorBase}/tasks/bad%21id`);
  assert.equal(response.status, 200);
  assert.match(await response.text(), /<div id="app"><\/div>/);
});

test("does not hide missing static files with the SPA shell", async () => {
  const response = await fetch(`${inspectorBase}/dist/missing.js`);
  assert.equal(response.status, 404);
});


test("bounds an unresponsive GET and task action with an upstream deadline", async () => {
  const silent = http.createServer((request) => {
    request.resume();
  });
  await new Promise((resolve) => silent.listen(0, "127.0.0.1", resolve));
  const isolated = createInspectorServer({
    apiBase: new URL(`http://127.0.0.1:${silent.address().port}`),
    upstreamTimeoutMillis: 25,
  });
  await new Promise((resolve) => isolated.listen(0, "127.0.0.1", resolve));
  const base = `http://127.0.0.1:${isolated.address().port}`;
  try {
    const getResponse = await fetch(`${base}/api/v1/sessions/task-ok`);
    assert.equal(getResponse.status, 502);
    const actionResponse = await fetch(`${base}/api/v1/tasks/task-ok/cancel`, {
      method: "POST",
      headers: { origin: base },
    });
    assert.equal(actionResponse.status, 502);
  } finally {
    await new Promise((resolve) => isolated.close(resolve));
    await new Promise((resolve) => silent.close(resolve));
  }
});

test("rejects a non-loopback development listener", () => {
  assert.throws(
    () => readConfig({ HOME_AGENTS_WEB_HOST: "0.0.0.0" }),
    /must be a loopback address/,
  );
  assert.equal(readConfig({}).host, "127.0.0.1");
  assert.equal(readConfig({ HOME_AGENTS_WEB_HOST: "localhost" }).host, "127.0.0.1");
});

test("does not follow upstream redirects", async () => {
  const response = await fetch(`${inspectorBase}/api/v1/sessions/task-redirect`, { redirect: "manual" });

  assert.equal(response.status, 302);
  assert.equal(response.headers.get("location"), null);
  assert.equal(redirectRequests, 0);
});

test("forwards the next session page with its cursor", async () => {
  const firstBefore = upstreamRequests.length;
  const first = await fetch(`${inspectorBase}/api/v1/sessions?limit=50`);
  assert.equal(first.status, 200);
  const cursor = (await first.json()).next_cursor;
  assert.equal(cursor, "task-next");

  const secondBefore = upstreamRequests.length;
  const second = await fetch(`${inspectorBase}/api/v1/sessions?limit=50&cursor=${encodeURIComponent(cursor)}`);
  assert.equal(second.status, 200);
  assert.equal(upstreamRequests.length, firstBefore + 2);
  assert.equal(upstreamRequests[firstBefore].url, "/v1/sessions?limit=50");
  assert.equal(upstreamRequests[secondBefore].url, `/v1/sessions?limit=50&cursor=${cursor}`);
});

test("forwards only a same-origin cancellation request", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/cancel`, {
    method: "POST",
    headers: { origin: inspectorBase },
  });

  assert.equal(response.status, 202);
  assert.deepEqual(await response.json(), {
    task_id: "task-ok",
    attempt_id: "attempt-one",
    state: "cancelling",
  });
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "POST",
    url: "/v1/tasks/task-ok/cancel",
    host: `127.0.0.1:${upstream.address().port}`,
    contentLength: "0",
    origin: undefined,
  });
});

test("rejects cancellation without a matching loopback Origin", async () => {
  const before = upstreamRequests.length;
  for (const headers of [
    {},
    { origin: "http://attacker.example" },
    { origin: `http://localhost:${inspector.address().port}` },
    { origin: `http://127.0.0.1:${inspector.address().port + 1}` },
  ]) {
    const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/cancel`, { method: "POST", headers });
    assert.equal(response.status, 403);
  }
  assert.equal(upstreamRequests.length, before);
});

test("rejects cancellation requests with a fixed-length body", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/cancel`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "text/plain" },
    body: "unexpected",
  });

  assert.equal(response.status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects cancellation requests with a chunked body", async () => {
  const before = upstreamRequests.length;
  const status = await new Promise((resolve, reject) => {
    const request = http.request(
      {
        host: "127.0.0.1",
        port: inspector.address().port,
        path: "/api/v1/tasks/task-ok/cancel",
        method: "POST",
        headers: { origin: inspectorBase, "transfer-encoding": "chunked" },
      },
      (response) => {
        response.resume();
        response.on("end", () => resolve(response.statusCode));
      },
    );
    request.on("error", reject);
    request.write("unexpected");
    request.end();
  });

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects cancellation with a non-loopback Host", async () => {
  const before = upstreamRequests.length;
  const status = await rawRequest(
    inspector.address().port,
    "/api/v1/tasks/task-ok/cancel",
    { host: "attacker.example:8081", origin: "http://attacker.example:8081" },
    "POST",
  );

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects cancellation paths with queries or other methods", async () => {
  const before = upstreamRequests.length;
  const queried = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/cancel?attempt=one`, {
    method: "POST",
    headers: { origin: inspectorBase },
  });
  assert.equal(queried.status, 404);
  const getCancel = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/cancel`);
  assert.equal(getCancel.status, 405);
  assert.equal(getCancel.headers.get("allow"), "POST");
  assert.equal(upstreamRequests.length, before);
});

test("bounds an unresponsive task creation upstream with an absolute deadline", async () => {
  const silent = http.createServer((request) => {
    request.resume();
  });
  await new Promise((resolve) => silent.listen(0, "127.0.0.1", resolve));
  const isolated = createInspectorServer({
    apiBase: new URL(`http://127.0.0.1:${silent.address().port}`),
    createTimeoutMillis: 25,
  });
  await new Promise((resolve) => isolated.listen(0, "127.0.0.1", resolve));
  const base = `http://127.0.0.1:${isolated.address().port}`;
  try {
    const started = Date.now();
    const response = await fetch(`${base}/api/v1/tasks`, {
      method: "POST",
      headers: { origin: base, "content-type": "application/json" },
      body: JSON.stringify({ prompt: "do work" }),
    });
    assert.equal(response.status, 502);
    assert.ok(Date.now() - started < 1000);
  } finally {
    await new Promise((resolve) => isolated.close(resolve));
    await new Promise((resolve) => silent.close(resolve));
  }
});

test("forwards only a same-origin JSON task creation request", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ prompt: "do work", repository: "demo" }),
  });

  assert.equal(response.status, 202);
  assert.deepEqual(await response.json(), { task_id: "task-new" });
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "POST",
    url: "/v1/tasks",
    host: `127.0.0.1:${upstream.address().port}`,
    contentLength: "40",
    contentType: "application/json",
    client: "web-dev",
    origin: undefined,
    body: { prompt: "do work", repository: "demo" },
  });
});

test("forwards the byte length of a multibyte task prompt", async () => {
  const before = upstreamRequests.length;
  const payload = { prompt: "日本語" };
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify(payload),
  });

  assert.equal(response.status, 202);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].contentLength, String(Buffer.byteLength(JSON.stringify(payload))));
  assert.deepEqual(upstreamRequests[before].body, payload);
});

test("rejects task creation without a matching loopback Origin", async () => {
  const before = upstreamRequests.length;
  for (const headers of [
    { "content-type": "application/json" },
    { origin: "http://attacker.example", "content-type": "application/json" },
    { origin: `http://localhost:${inspector.address().port}`, "content-type": "application/json" },
    { origin: `http://127.0.0.1:${inspector.address().port + 1}`, "content-type": "application/json" },
  ]) {
    const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
      method: "POST",
      headers,
      body: JSON.stringify({ prompt: "do work" }),
    });
    assert.equal(response.status, 403);
  }
  assert.equal(upstreamRequests.length, before);
});

test("rejects task creation with the wrong content type", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "text/plain" },
    body: JSON.stringify({ prompt: "do work" }),
  });

  assert.equal(response.status, 415);
  assert.equal(upstreamRequests.length, before);
});

test("rejects task creation without a body", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
  });

  assert.equal(response.status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects malformed task creation JSON", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: "{not json",
  });

  assert.equal(response.status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects an oversized task creation body", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ prompt: "x".repeat(16 * 1024 * 1024 + 1) }),
  });

  assert.equal(response.status, 413);
  assert.equal((await response.json()).error.message, "request body is too large");
  assert.equal(upstreamRequests.length, before);
});

test("rejects a truncated task creation body without contacting upstream", async () => {
  const before = upstreamRequests.length;
  const response = await new Promise((resolve) => {
    const socket = net.connect(inspector.address().port, "127.0.0.1", () => {
      socket.write(
        `POST /api/v1/tasks HTTP/1.1\r\nHost: 127.0.0.1:${inspector.address().port}\r\nOrigin: ${inspectorBase}\r\nContent-Type: application/json\r\nContent-Length: 100\r\nConnection: close\r\n\r\n{"prompt":`,
      );
      socket.end();
    });
    let data = "";
    socket.on("data", (chunk) => {
      data += chunk.toString();
    });
    socket.on("error", () => {});
    socket.on("close", () => {
      const match = /^HTTP\/1\.1 (\d+)/.exec(data);
      resolve(match === null ? 0 : Number(match[1]));
    });
  });

  assert.equal(response, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects malformed UTF-8 task creation JSON", async () => {
  const before = upstreamRequests.length;
  const body = Buffer.concat([
    Buffer.from('{"prompt":"'),
    Buffer.from([0xff]),
    Buffer.from('"}'),
  ]);
  const status = await new Promise((resolve, reject) => {
    const request = http.request(
      {
        host: "127.0.0.1",
        port: inspector.address().port,
        path: "/api/v1/tasks",
        method: "POST",
        headers: {
          origin: inspectorBase,
          "content-type": "application/json",
          "content-length": String(body.length),
        },
      },
      (response) => {
        response.resume();
        response.on("end", () => resolve(response.statusCode));
      },
    );
    request.on("error", reject);
    request.end(body);
  });

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects chunked task creation", async () => {
  const before = upstreamRequests.length;
  const status = await new Promise((resolve, reject) => {
    const request = http.request(
      {
        host: "127.0.0.1",
        port: inspector.address().port,
        path: "/api/v1/tasks",
        method: "POST",
        headers: {
          origin: inspectorBase,
          "content-type": "application/json",
          "transfer-encoding": "chunked",
        },
      },
      (response) => {
        response.resume();
        response.on("end", () => resolve(response.statusCode));
      },
    );
    request.on("error", reject);
    request.write(JSON.stringify({ prompt: "do work" }));
    request.end();
  });

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects task creation paths with queries", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks?force=1`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ prompt: "do work" }),
  });

  assert.equal(response.status, 404);
  assert.equal(upstreamRequests.length, before);
});

test("forwards only a same-origin resume request with the development label", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/resume`, {
    method: "POST",
    headers: { origin: inspectorBase },
  });

  assert.equal(response.status, 202);
  assert.deepEqual(await response.json(), {
    task_id: "task-ok",
    attempt_id: "attempt-two",
    state: "queued",
  });
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "POST",
    url: "/v1/tasks/task-ok/resume",
    host: `127.0.0.1:${upstream.address().port}`,
    contentLength: "0",
    client: "web-dev",
    origin: undefined,
  });
});

test("forwards only a same-origin instruction request with the development label", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/messages`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ prompt: "next change" }),
  });

  assert.equal(response.status, 202);
  assert.deepEqual(await response.json(), {
    task_id: "task-ok",
    attempt_id: "attempt-three",
    state: "queued",
  });
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "POST",
    url: "/v1/tasks/task-ok/messages",
    host: `127.0.0.1:${upstream.address().port}`,
    contentLength: "24",
    contentType: "application/json",
    client: "web-dev",
    origin: undefined,
    body: { prompt: "next change" },
  });
});

test("rejects an instruction without a matching loopback Origin", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/messages`, {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify({ prompt: "next change" }),
  });

  assert.equal(response.status, 403);
  assert.equal(upstreamRequests.length, before);
});

test("forwards a workspace file listing query", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/files?path=src`);

  assert.equal(response.status, 200);
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "GET",
    url: "/v1/tasks/task-ok/files?path=src",
    host: `127.0.0.1:${upstream.address().port}`,
  });
});

test("accepts workspace paths up to the backend byte limit", async () => {
  const before = upstreamRequests.length;
  const longPath = "a".repeat(2049);
  const accepted = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/files?path=${longPath}`);
  assert.equal(accepted.status, 200);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].url, `/v1/tasks/task-ok/files?path=${longPath}`);

  const tooLong = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/file?path=${"b".repeat(4097)}`);
  assert.equal(tooLong.status, 404);
  assert.equal(upstreamRequests.length, before + 1);
});

test("forwards a same-origin workspace file save", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/file`, {
    method: "PUT",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ path: "src/Main.elm", content: "hello", expected_content: "old" }),
  });

  assert.equal(response.status, 200);
  assert.deepEqual(await response.json(), { path: "src/Main.elm", size: 12 });
  assert.equal(upstreamRequests.length, before + 1);
  assert.deepEqual(upstreamRequests[before], {
    method: "PUT",
    url: "/v1/tasks/task-ok/file",
    host: `127.0.0.1:${upstream.address().port}`,
    contentLength: String(Buffer.byteLength(JSON.stringify({ path: "src/Main.elm", content: "hello", expected_content: "old" }))),
    contentType: "application/json",
    client: "web-dev",
    origin: undefined,
    body: { path: "src/Main.elm", content: "hello", expected_content: "old" },
  });
});

test("forwards a bounded workspace file save whose escaped JSON exceeds 256 KiB", async () => {
  const before = upstreamRequests.length;
  const content = "\\".repeat(90 * 1024);
  const expected = "\\".repeat(90 * 1024);
  const body = JSON.stringify({ path: "src/Main.elm", content, expected_content: expected });
  assert.ok(Buffer.byteLength(body) > 256 * 1024);
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/file`, {
    method: "PUT",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body,
  });

  assert.equal(response.status, 200);
  assert.equal(upstreamRequests.length, before + 1);
  assert.equal(upstreamRequests[before].body.content.length, 90 * 1024);
});

test("rejects an oversized workspace file save body", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/file`, {
    method: "PUT",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: JSON.stringify({ path: "src/Main.elm", content: "x".repeat(2 * 1024 * 1024), expected_content: "" }),
  });

  assert.equal(response.status, 413);
  assert.equal(upstreamRequests.length, before);
});

test("reports method-specific Allow headers on 405 responses", async () => {
  const before = upstreamRequests.length;
  const putMessages = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/messages`, {
    method: "PUT",
    headers: { origin: inspectorBase, "content-type": "application/json" },
    body: "{}",
  });
  assert.equal(putMessages.status, 405);
  assert.equal(putMessages.headers.get("allow"), "POST");

  const postSession = await fetch(`${inspectorBase}/api/v1/sessions/task-ok`, { method: "POST" });
  assert.equal(postSession.status, 405);
  assert.equal(postSession.headers.get("allow"), "GET");

  const unmatched = await fetch(`${inspectorBase}/api/v1/unknown-task-route`, { method: "POST" });
  assert.equal(unmatched.status, 404);
  assert.equal(unmatched.headers.get("allow"), null);
  assert.equal(upstreamRequests.length, before);
});

test("rejects a workspace file save without a matching loopback Origin", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/file`, {
    method: "PUT",
    headers: { "content-type": "application/json" },
    body: JSON.stringify({ path: "src/Main.elm", content: "hello", expected_content: "old" }),
  });

  assert.equal(response.status, 403);
  assert.equal(upstreamRequests.length, before);
});

test("rejects resume without a matching loopback Origin", async () => {
  const before = upstreamRequests.length;
  for (const headers of [
    {},
    { origin: "http://attacker.example" },
    { origin: `http://localhost:${inspector.address().port}` },
    { origin: `http://127.0.0.1:${inspector.address().port + 1}` },
  ]) {
    const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/resume`, { method: "POST", headers });
    assert.equal(response.status, 403);
  }
  assert.equal(upstreamRequests.length, before);
});

test("rejects resume requests with a fixed-length body", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/resume`, {
    method: "POST",
    headers: { origin: inspectorBase, "content-type": "text/plain" },
    body: "unexpected",
  });

  assert.equal(response.status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects resume requests with a chunked body", async () => {
  const before = upstreamRequests.length;
  const status = await new Promise((resolve, reject) => {
    const request = http.request(
      {
        host: "127.0.0.1",
        port: inspector.address().port,
        path: "/api/v1/tasks/task-ok/resume",
        method: "POST",
        headers: { origin: inspectorBase, "transfer-encoding": "chunked" },
      },
      (response) => {
        response.resume();
        response.on("end", () => resolve(response.statusCode));
      },
    );
    request.on("error", reject);
    request.write("unexpected");
    request.end();
  });

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects resume with a non-loopback Host", async () => {
  const before = upstreamRequests.length;
  const status = await rawRequest(
    inspector.address().port,
    "/api/v1/tasks/task-ok/resume",
    { host: "attacker.example:8081", origin: "http://attacker.example:8081" },
    "POST",
  );

  assert.equal(status, 400);
  assert.equal(upstreamRequests.length, before);
});

test("rejects resume paths with queries or other methods", async () => {
  const before = upstreamRequests.length;
  const queried = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/resume?attempt=two`, {
    method: "POST",
    headers: { origin: inspectorBase },
  });
  assert.equal(queried.status, 404);
  const getResume = await fetch(`${inspectorBase}/api/v1/tasks/task-ok/resume`);
  assert.equal(getResume.status, 405);
  assert.equal(getResume.headers.get("allow"), "POST");
  assert.equal(upstreamRequests.length, before);
});

test("rejects non-GET requests without contacting upstream", async () => {
  const before = upstreamRequests.length;
  const response = await fetch(`${inspectorBase}/api/v1/sessions/task-ok`, { method: "POST" });

  assert.equal(response.status, 405);
  assert.equal(upstreamRequests.length, before);
});

function fakeFaviconEnvironment() {
  const calls = [];
  const link = { href: "/favicon.png" };
  const listeners = {};
  const baseImage = {
    complete: false,
    naturalWidth: 0,
    addEventListener(type, handler) {
      listeners[type] = listeners[type] || [];
      listeners[type].push(handler);
    },
    set src(value) {
      this._src = value;
    },
    get src() {
      return this._src;
    },
    finish(type, naturalWidth) {
      this.complete = true;
      this.naturalWidth = naturalWidth;
      for (const handler of listeners[type] || []) handler();
    },
  };
  const context = {
    font: "",
    beginPath() {},
    arc(x, y, radius) {
      calls.push(["arc", x, y, radius]);
    },
    fill() {},
    stroke() {},
    drawImage() {
      calls.push(["drawImage"]);
    },
    fillText(label, x, y) {
      calls.push(["fillText", label, this.font, x, y]);
    },
  };
  const document = {
    createElement(tag) {
      if (tag !== "canvas") throw new Error("unexpected element " + tag);
      return {
        width: 0,
        height: 0,
        getContext() {
          return context;
        },
        toDataURL() {
          return "data:image/png;base64,STUB";
        },
      };
    },
  };
  return { calls, link, baseImage, document };
}

function makeFaviconUpdater(env) {
  return createFaviconUpdater({
    document: env.document,
    Image: function FakeImage() {
      return env.baseImage;
    },
    link: env.link,
    baseHref: "/favicon.png",
  });
}

test("favicon applies the latest pending count after the base image loads", () => {
  const env = fakeFaviconEnvironment();
  const updater = makeFaviconUpdater(env);
  updater.update(3);
  updater.update(2);
  assert.deepEqual(env.calls, []);
  assert.equal(env.link.href, "/favicon.png");
  env.baseImage.finish("load", 64);
  assert.deepEqual(env.calls.filter((call) => call[0] === "fillText").map((call) => call[1]), ["2"]);
  assert.equal(env.link.href, "data:image/png;base64,STUB");
});

test("favicon updates counts, handles multi-digit labels, and restores the base icon at zero", () => {
  const env = fakeFaviconEnvironment();
  const updater = makeFaviconUpdater(env);
  env.baseImage.finish("load", 64);
  updater.update(12);
  updater.update(120);
  updater.update(0);
  const labels = env.calls.filter((call) => call[0] === "fillText");
  assert.deepEqual(labels.map((call) => call[1]), ["12", "99+"]);
  assert.match(labels[0][2], /24px/);
  assert.match(labels[1][2], /16px/);
  assert.equal(env.link.href, "/favicon.png");
});

test("favicon draws the badge even when the base image fails to load", () => {
  const env = fakeFaviconEnvironment();
  const updater = makeFaviconUpdater(env);
  updater.update(5);
  env.baseImage.finish("error", 0);
  assert.deepEqual(env.calls.filter((call) => call[0] === "fillText").map((call) => call[1]), ["5"]);
  assert.equal(env.link.href, "data:image/png;base64,STUB");
});

test("favicon badge and stroke stay inside the canvas for all label sizes", () => {
  const env = fakeFaviconEnvironment();
  const updater = makeFaviconUpdater(env);
  env.baseImage.finish("load", 64);
  updater.update(1);
  updater.update(12);
  updater.update(99);
  updater.update(100);
  const arcs = env.calls.filter((call) => call[0] === "arc");
  assert.equal(arcs.length, 4);
  for (const [, x, y, radius] of arcs) {
    assert.ok(x + radius + 1.5 <= 64, "right edge inside canvas");
    assert.ok(y + radius + 1.5 <= 64, "bottom edge inside canvas");
    assert.ok(x - radius - 1.5 >= 0, "left edge inside canvas");
    assert.ok(y - radius - 1.5 >= 0, "top edge inside canvas");
  }
  const texts = env.calls.filter((call) => call[0] === "fillText");
  assert.deepEqual(texts.map((call) => call[1]), ["1", "12", "99", "99+"]);
  for (const [, , , x, y] of texts) {
    assert.ok(x > 0 && x < 64);
    assert.ok(y > 0 && y < 64);
  }
});
