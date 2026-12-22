#!/usr/bin/env node
import { createReadStream, realpathSync, statSync } from "node:fs";
import http from "node:http";
import { extname, isAbsolute, relative as relativePath, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const webRoot = resolve(fileURLToPath(new URL(".", import.meta.url)));

const taskIdPattern = /^[A-Za-z0-9_][A-Za-z0-9._-]{0,127}$/;
const sessionRoute = /^\/api\/v1\/sessions\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})$/;
const taskLogsRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/logs$/;
const taskCancelRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/cancel$/;
const taskResumeRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/resume$/;
const taskMessageRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/messages$/;
const taskFilesRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/files$/;
const taskFileRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/file$/;
const taskAttachmentRoute = /^\/api\/v1\/tasks\/([A-Za-z0-9_][A-Za-z0-9._-]{0,127})\/attachments\/([A-Za-z0-9_][A-Za-z0-9._-]{0,255})$/;
const taskUiRoute = /^\/tasks\/[^/]+$/;
const taskCreatePath = "/api/v1/tasks";
const maxCreateBodyBytes = 256 * 1024;
const maxAttachmentBodyBytes = 16 * 1024 * 1024;
const maxWorkspaceBodyBytes = 2 * 1024 * 1024;
const allowedAttachmentContentTypes = new Set(["image/png", "image/jpeg", "image/webp"]);

const mimeTypes = new Map([
  [".css", "text/css; charset=utf-8"],
  [".html", "text/html; charset=utf-8"],
  [".js", "text/javascript; charset=utf-8"],
  [".png", "image/png"],
]);

const securityHeaders = {
  "x-frame-options": "DENY",
  "content-security-policy": "frame-ancestors 'none'",
  "x-content-type-options": "nosniff",
};

export function createInspectorServer({ apiBase, root = webRoot, createTimeoutMillis = 190000, upstreamTimeoutMillis = 30000 }) {
  return http.createServer((request, response) => {
    for (const [name, value] of Object.entries(securityHeaders)) {
      response.setHeader(name, value);
    }
    if (!isLoopbackAuthority(request.headers.host, request.socket.localPort)) {
      sendJson(response, 400, { error: { code: "invalid_host", message: "invalid Host header" } });
      return;
    }
    if (request.url?.startsWith("/api/")) {
      proxyApi(request, response, apiBase, createTimeoutMillis, upstreamTimeoutMillis);
    } else {
      serveStatic(request, response, root);
    }
  });
}

function isLoopbackAuthority(host, port) {
  if (typeof host !== "string") return false;
  const normalized = host.toLowerCase();
  return [`127.0.0.1:${port}`, `localhost:${port}`, `[::1]:${port}`].includes(normalized);
}

export function apiConnectionHostname(apiBase) {
  return apiBase.hostname.replace(/^\[(.*)\]$/, "$1");
}

function serveStatic(request, response, root) {
  if (request.method !== "GET" && request.method !== "HEAD") {
    sendText(response, 405, "method not allowed\n");
    return;
  }

  let requestPath;
  try {
    requestPath = new URL(request.url, "http://localhost").pathname;
  } catch {
    sendText(response, 400, "bad request\n");
    return;
  }
  const relative = requestPath === "/" ? "index.html" : requestPath.slice(1);
  try {
    serveStaticFile(root, relative, request, response);
  } catch {
    if (taskUiRoute.test(requestPath)) {
      try {
        serveStaticFile(root, "index.html", request, response);
      } catch {
        sendText(response, 404, "not found\n");
      }
    } else {
      sendText(response, 404, "not found\n");
    }
  }
}

function isAllowedStaticPath(relative) {
  if (relative === "index.html" || relative === "styles.css" || relative === "favicon.png" || relative === "favicon.js") return true;
  return relative.startsWith("dist/") && relative.length > "dist/".length;
}

function isWithinRoot(root, candidate) {
  const rel = relativePath(root, candidate);
  return rel !== "" && !rel.startsWith("..") && !isAbsolute(rel);
}

function serveStaticFile(root, relative, request, response) {
  if (!isAllowedStaticPath(relative)) throw new Error("not allowed");
  const filePath = resolve(root, relative);
  if (!isWithinRoot(root, filePath)) throw new Error("not allowed");

  const realRoot = realpathSync(root);
  const realFilePath = realpathSync(filePath);
  if (!isWithinRoot(realRoot, realFilePath)) throw new Error("not allowed");

  serveFile(realFilePath, request, response);
}

function serveFile(filePath, request, response) {
  const stat = statSync(filePath);
  if (!stat.isFile()) throw new Error("not a file");
  response.writeHead(200, {
    "content-type": mimeTypes.get(extname(filePath)) ?? "application/octet-stream",
    "cache-control": "no-store",
  });
  if (request.method === "HEAD") {
    response.end();
  } else {
    createReadStream(filePath).pipe(response);
  }
}

function proxyApi(request, response, apiBase, createTimeoutMillis, upstreamTimeoutMillis) {
  if (request.method === "PUT") {
    const fileMatch = taskFileRoute.exec(request.url);
    if (fileMatch === null) {
      sendMethodNotAllowed(response, request.url, "method not allowed");
      return;
    }
    proxyJsonRequest(request, response, apiBase, "PUT", `/v1/tasks/${fileMatch[1]}/file`, createTimeoutMillis, maxWorkspaceBodyBytes);
    return;
  }
  if (request.method === "POST") {
    if (request.url === taskCreatePath) {
      proxyJsonRequest(request, response, apiBase, "POST", "/v1/tasks", createTimeoutMillis, maxAttachmentBodyBytes);
      return;
    }
    const cancelMatch = taskCancelRoute.exec(request.url);
    const resumeMatch = taskResumeRoute.exec(request.url);
    const messageMatch = taskMessageRoute.exec(request.url);
    if (messageMatch !== null) {
      proxyJsonRequest(request, response, apiBase, "POST", `/v1/tasks/${messageMatch[1]}/messages`, createTimeoutMillis, maxAttachmentBodyBytes);
      return;
    }
    if (cancelMatch === null && resumeMatch === null) {
      sendMethodNotAllowed(response, request.url, "method not allowed");
      return;
    }
    if (!isSameOrigin(request)) {
      sendJson(response, 403, { error: { code: "invalid_origin", message: "the request requires a same-origin Origin" } });
      return;
    }
    const contentLength = request.headers["content-length"];
    if (request.headers["transfer-encoding"] !== undefined || (contentLength !== undefined && contentLength !== "0")) {
      sendJson(response, 400, { error: { code: "invalid_request", message: "task actions must not include a request body" } });
      request.resume();
      return;
    }
    if (cancelMatch !== null) {
      proxyTaskAction(request, response, apiBase, cancelMatch[1], "cancel", {}, upstreamTimeoutMillis);
    } else {
      proxyTaskAction(request, response, apiBase, resumeMatch[1], "resume", { "x-home-agents-client": "web-dev" }, upstreamTimeoutMillis);
    }
    return;
  }
  if (request.method !== "GET") {
    sendMethodNotAllowed(response, request.url, "method not allowed");
    return;
  }
  if (!allowedMethods(request.url).includes("GET")) {
    sendMethodNotAllowed(response, request.url, "method not allowed");
    return;
  }

  const detailMatch = sessionRoute.exec(request.url);
  const listPath = detailMatch === null ? sessionListPath(request.url) : null;
  const logsPath = detailMatch === null && listPath === null ? taskLogsPath(request.url) : null;
  const filesPath = detailMatch === null && listPath === null && logsPath === null ? taskFilesPath(request.url) : null;
  const filePath = detailMatch === null && listPath === null && logsPath === null && filesPath === null ? taskFilePath(request.url) : null;
  const attachmentMatch = detailMatch === null && listPath === null && logsPath === null && filesPath === null && filePath === null ? taskAttachmentRoute.exec(request.url) : null;
  if (detailMatch === null && listPath === null && logsPath === null && filesPath === null && filePath === null && attachmentMatch === null) {
    sendJson(response, 404, { error: { code: "not_found", message: "only task reads are proxied" } });
    return;
  }
  const upstreamPath =
    detailMatch !== null
      ? `/v1/sessions/${detailMatch[1]}`
      : (listPath !== null ? listPath : logsPath !== null ? logsPath : filesPath !== null ? filesPath : filePath !== null ? filePath : `/v1/tasks/${attachmentMatch[1]}/attachments/${attachmentMatch[2]}`);

  const upstream = http.request(
    {
      protocol: apiBase.protocol,
      hostname: apiConnectionHostname(apiBase),
      port: apiBase.port,
      method: "GET",
      path: upstreamPath,
      headers: {
        accept: "application/json",
        host: apiBase.host,
      },
    },
    (upstreamResponse) => {
      writeProxyResponseHead(response, upstreamResponse, attachmentMatch !== null);
      upstreamResponse.pipe(response);
      upstreamResponse.on("end", () => clearTimeout(deadline));
      upstreamResponse.on("close", () => {
        clearTimeout(deadline);
        if (!upstreamResponse.complete) response.destroy();
      });
    },
  );
  const deadline = setTimeout(() => {
    upstream.destroy(new Error("upstream deadline exceeded"));
  }, upstreamTimeoutMillis);

  upstream.on("error", () => {
    clearTimeout(deadline);
    if (!response.headersSent) {
      response.writeHead(502, { "content-type": "application/json; charset=utf-8" });
      response.end(JSON.stringify({ error: { code: "backend_unavailable", message: "the API is unavailable" } }));
    } else {
      response.destroy();
    }
  });

  request.pipe(upstream);
}

function writeProxyResponseHead(response, upstreamResponse, preserveContentType = false) {
  const upstreamType = upstreamResponse.headers["content-type"] ?? "application/octet-stream";
  const status = upstreamResponse.statusCode ?? 502;
  const contentType = !preserveContentType
    ? "application/json; charset=utf-8"
    : status >= 200 && status < 300
      ? (allowedAttachmentContentTypes.has(upstreamType.split(";")[0].trim().toLowerCase()) ? upstreamType : "application/octet-stream")
      : "application/json; charset=utf-8";
  response.writeHead(status, {
    "content-type": contentType,
    "cache-control": "no-store",
  });
}

function sendMethodNotAllowed(response, rawUrl, message) {
  const methods = allowedMethods(rawUrl);
  if (methods.length === 0) {
    sendJson(response, 404, { error: { code: "not_found", message: "not found" } });
    return;
  }
  response.writeHead(405, {
    "content-type": "application/json; charset=utf-8",
    allow: methods.join(", "),
  });
  response.end(JSON.stringify({ error: { code: "read_only", message } }));
}

function allowedMethods(rawUrl) {
  if (rawUrl === taskCreatePath) return ["POST"];
  if ([taskMessageRoute, taskCancelRoute, taskResumeRoute].some((route) => route.test(rawUrl))) {
    return ["POST"];
  }
  if (taskFileRoute.test(rawUrl)) return ["GET", "PUT"];
  if (taskAttachmentRoute.test(rawUrl)) return ["GET"];
  if (
    sessionRoute.test(rawUrl) ||
    sessionListPath(rawUrl) !== null ||
    taskLogsPath(rawUrl) !== null ||
    taskFilesPath(rawUrl) !== null ||
    taskFilePath(rawUrl) !== null
  ) {
    return ["GET"];
  }
  return [];
}

function isSameOrigin(request) {
  const origin = request.headers.origin;
  const host = request.headers.host;
  return typeof origin === "string" && typeof host === "string" && origin === `http://${host.toLowerCase()}`;
}

function proxyJsonRequest(request, response, apiBase, method, upstreamPath, createTimeoutMillis, maxBodyBytes = maxCreateBodyBytes) {
  if (!isSameOrigin(request)) {
    sendJson(response, 403, { error: { code: "invalid_origin", message: "the request requires a same-origin Origin" } });
    request.resume();
    return;
  }
  const contentType = request.headers["content-type"];
  if (typeof contentType !== "string" || !/^application\/json(?:\s*;\s*charset=utf-8)?$/i.test(contentType)) {
    sendJson(response, 415, { error: { code: "invalid_content_type", message: "request requires application/json" } });
    request.resume();
    return;
  }
  const contentLength = request.headers["content-length"];
  if (request.headers["transfer-encoding"] !== undefined || contentLength === undefined || !/^[1-9][0-9]*$/.test(contentLength)) {
    sendJson(response, 400, { error: { code: "invalid_request", message: "request requires a declared JSON body" } });
    request.resume();
    return;
  }
  if (Number(contentLength) > maxBodyBytes) {
    sendJson(response, 413, { error: { code: "body_too_large", message: "request body is too large" } });
    request.resume();
    return;
  }

  const chunks = [];
  let received = 0;
  let settled = false;
  const reject = (status, code, message) => {
    if (settled) return;
    settled = true;
    sendJson(response, status, { error: { code, message } });
    request.resume();
  };

  request.on("data", (chunk) => {
    if (settled) return;
    received += chunk.length;
    if (received > maxBodyBytes) {
      reject(413, "body_too_large", "request body is too large");
      return;
    }
    chunks.push(chunk);
  });
  request.on("aborted", () => {
    reject(400, "invalid_request", "the request was incomplete");
  });
  request.on("error", () => {
    reject(400, "invalid_request", "the request was incomplete");
  });
  request.on("end", () => {
    if (settled) return;
    const body = Buffer.concat(chunks);
    if (body.length === 0 || body.length !== Number(contentLength)) {
      reject(400, "invalid_request", "the request was incomplete");
      return;
    }
    let parsed;
    try {
      const text = new TextDecoder("utf-8", { fatal: true }).decode(body);
      parsed = JSON.parse(text);
    } catch {
      reject(400, "invalid_request", "request requires valid UTF-8 JSON");
      return;
    }
    if (
      method === "POST" &&
      body.length > maxCreateBodyBytes &&
      !(parsed !== null && typeof parsed === "object" && Array.isArray(parsed.attachments) && parsed.attachments.length > 0)
    ) {
      reject(413, "body_too_large", "request body is too large");
      return;
    }
    settled = true;
    const upstream = http.request(
      {
        protocol: apiBase.protocol,
        hostname: apiConnectionHostname(apiBase),
        port: apiBase.port,
        method,
        path: upstreamPath,
        headers: {
          accept: "application/json",
          "content-type": "application/json",
          host: apiBase.host,
          "content-length": String(body.length),
          "x-home-agents-client": "web-dev",
        },
      },
      (upstreamResponse) => {
        writeProxyResponseHead(response, upstreamResponse);
        upstreamResponse.pipe(response);
        upstreamResponse.on("end", () => clearTimeout(deadline));
        upstreamResponse.on("close", () => {
          clearTimeout(deadline);
          if (!upstreamResponse.complete) response.destroy();
        });
      },
    );

    const deadline = setTimeout(() => {
      upstream.destroy(new Error("request deadline exceeded"));
    }, createTimeoutMillis);
    upstream.on("error", () => {
      clearTimeout(deadline);
      if (!response.headersSent) {
        response.writeHead(502, { "content-type": "application/json; charset=utf-8" });
        response.end(JSON.stringify({ error: { code: "backend_unavailable", message: "the API is unavailable" } }));
      } else {
        response.destroy();
      }
    });
    upstream.end(body);
  });
}

function proxyTaskAction(request, response, apiBase, taskId, action, extraHeaders = {}, upstreamTimeoutMillis = 30000) {
  const upstream = http.request(
    {
      protocol: apiBase.protocol,
      hostname: apiConnectionHostname(apiBase),
      port: apiBase.port,
      method: "POST",
      path: `/v1/tasks/${taskId}/${action}`,
      headers: {
        accept: "application/json",
        host: apiBase.host,
        "content-length": "0",
        ...extraHeaders,
      },
    },
    (upstreamResponse) => {
      writeProxyResponseHead(response, upstreamResponse);
      upstreamResponse.pipe(response);
      upstreamResponse.on("end", () => clearTimeout(deadline));
      upstreamResponse.on("close", () => {
        clearTimeout(deadline);
        if (!upstreamResponse.complete) response.destroy();
      });
    },
  );
  const deadline = setTimeout(() => {
    upstream.destroy(new Error("upstream deadline exceeded"));
  }, upstreamTimeoutMillis);

  upstream.on("error", () => {
    clearTimeout(deadline);
    if (!response.headersSent) {
      response.writeHead(502, { "content-type": "application/json; charset=utf-8" });
      response.end(JSON.stringify({ error: { code: "backend_unavailable", message: "the API is unavailable" } }));
    } else {
      response.destroy();
    }
  });

  request.resume();
  upstream.end();
}

function sessionListPath(rawUrl) {
  const queryIndex = rawUrl.indexOf("?");
  const rawPath = queryIndex === -1 ? rawUrl : rawUrl.slice(0, queryIndex);
  if (rawPath !== "/api/v1/sessions") return null;

  let parsed;
  try {
    parsed = new URL(rawUrl, "http://localhost");
  } catch {
    return null;
  }
  if (parsed.pathname !== "/api/v1/sessions") return null;

  const params = parsed.searchParams;
  const seen = new Set();
  for (const key of params.keys()) {
    if ((key !== "limit" && key !== "cursor") || seen.has(key)) return null;
    seen.add(key);
  }

  const limit = params.get("limit");
  if (limit !== null && !/^(?:[1-9][0-9]?|100)$/.test(limit)) return null;
  const cursor = params.get("cursor");
  if (cursor !== null && !taskIdPattern.test(cursor)) return null;

  const query = new URLSearchParams();
  if (limit !== null) query.set("limit", limit);
  if (cursor !== null) query.set("cursor", cursor);
  return "/v1/sessions" + (query.toString() === "" ? "" : `?${query.toString()}`);
}

function taskLogsPath(rawUrl) {
  const queryIndex = rawUrl.indexOf("?");
  const rawPath = queryIndex === -1 ? rawUrl : rawUrl.slice(0, queryIndex);
  const match = taskLogsRoute.exec(rawPath);
  if (match === null) return null;

  let parsed;
  try {
    parsed = new URL(rawUrl, "http://localhost");
  } catch {
    return null;
  }
  const params = parsed.searchParams;
  const seen = new Set();
  for (const key of params.keys()) {
    if ((key !== "limit" && key !== "since") || seen.has(key)) return null;
    seen.add(key);
  }

  const limit = params.get("limit");
  if (limit !== null && !/^(?:[1-9][0-9]{0,2}|1000)$/.test(limit)) return null;
  const since = params.get("since");
  if (since !== null && !/^(?:0|[1-9][0-9]*)$/.test(since)) return null;

  const query = new URLSearchParams();
  if (limit !== null) query.set("limit", limit);
  if (since !== null) query.set("since", since);
  return `/v1/tasks/${match[1]}/logs` + (query.toString() === "" ? "" : `?${query.toString()}`);
}

function taskFilesPath(rawUrl) {
  return taskWorkspacePath(rawUrl, taskFilesRoute, "files");
}

function taskFilePath(rawUrl) {
  return taskWorkspacePath(rawUrl, taskFileRoute, "file");
}

function taskWorkspacePath(rawUrl, route, suffix) {
  const queryIndex = rawUrl.indexOf("?");
  const rawPath = queryIndex === -1 ? rawUrl : rawUrl.slice(0, queryIndex);
  const match = route.exec(rawPath);
  if (match === null) return null;

  let parsed;
  try {
    parsed = new URL(rawUrl, "http://localhost");
  } catch {
    return null;
  }
  const params = parsed.searchParams;
  const seen = new Set();
  for (const key of params.keys()) {
    if (key !== "path" || seen.has(key)) return null;
    seen.add(key);
  }
  const path = params.get("path");
  if (path !== null && (Buffer.byteLength(path, "utf8") > 4096 || path.includes("\u0000"))) return null;

  const query = new URLSearchParams();
  if (path !== null) query.set("path", path);
  return `/v1/tasks/${match[1]}/${suffix}` + (query.toString() === "" ? "" : `?${query.toString()}`);
}

function sendText(response, statusCode, body) {
  response.writeHead(statusCode, { "content-type": "text/plain; charset=utf-8", "cache-control": "no-store" });
  response.end(body);
}

function sendJson(response, statusCode, body) {
  response.writeHead(statusCode, { "content-type": "application/json; charset=utf-8", "cache-control": "no-store" });
  response.end(JSON.stringify(body));
}

export function readConfig(env) {
  const configuredHost = env.HOME_AGENTS_WEB_HOST ?? "127.0.0.1";
  const host = configuredHost === "localhost" ? "127.0.0.1" : configuredHost;
  const port = Number(env.HOME_AGENTS_WEB_PORT ?? "8081");
  const apiBase = new URL(env.HOME_AGENTS_API_URL ?? "http://127.0.0.1:8080");

  if (!Number.isInteger(port) || port < 1 || port > 65535) {
    throw new Error("HOME_AGENTS_WEB_PORT must be a TCP port number");
  }
  if (apiBase.protocol !== "http:") {
    throw new Error("HOME_AGENTS_API_URL must use http:");
  }
  if (!["127.0.0.1", "::1"].includes(host)) {
    throw new Error("HOME_AGENTS_WEB_HOST must be a loopback address; the inspector has no authentication");
  }

  return { host, port, apiBase };
}

const isMain = process.argv[1] !== undefined && resolve(process.argv[1]) === fileURLToPath(import.meta.url);

if (isMain) {
  let config;
  try {
    config = readConfig(process.env);
  } catch (error) {
    console.error(error.message);
    process.exit(1);
  }

  const server = createInspectorServer({ apiBase: config.apiBase });
  server.listen(config.port, config.host, () => {
    console.log(`home-agents inspector: http://${config.host}:${config.port}/ (API ${config.apiBase.href})`);
  });
}
