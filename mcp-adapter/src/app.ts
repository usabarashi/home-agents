import { randomUUID } from "node:crypto";
import type { Express, NextFunction, Request, Response } from "express";
import type { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import { StreamableHTTPServerTransport } from "@modelcontextprotocol/sdk/server/streamableHttp.js";
import express from "express";
import { hostHeaderValidation, localhostHostValidation } from "@modelcontextprotocol/sdk/server/middleware/hostHeaderValidation.js";
import { validateStrictJson } from "./strictJson.js";
import { isInitializeRequest } from "@modelcontextprotocol/sdk/types.js";
import { AccessJwtVerifier, createAccessJwtMiddleware } from "./accessJwt.js";
import type { ApiClient } from "./apiClient.js";
import type { AdapterConfig } from "./config.js";
import { createMcpServer } from "./mcpServer.js";

interface Session {
  transport: StreamableHTTPServerTransport;
  server: McpServer;
  lastSeen: number;
  activeRequests: number;
}

function sessionIdOf(request: { headers: Record<string, string | string[] | undefined> }): string | undefined {
  const value = request.headers["mcp-session-id"];
  return Array.isArray(value) ? value[0] : value;
}

export function createAdapterApp(config: AdapterConfig, api: ApiClient): Express {
  const app = express();
  if (config.allowedHosts.length > 0) {
    app.use(hostHeaderValidation(config.allowedHosts));
  } else if (["127.0.0.1", "localhost", "::1"].includes(config.host)) {
    app.use(localhostHostValidation());
  }
  app.use((request, response, next) => {
    const contentType = request.headers["content-type"];
    if (typeof contentType === "string") {
      const charset = /charset\s*=\s*([^;\s]+)/i.exec(contentType)?.[1];
      if (charset !== undefined && !/^utf-?8$/i.test(charset.replaceAll('"', ""))) {
        response.status(415).json({ error: "unsupported_content_encoding" });
        return;
      }
    }
    next();
  });
  app.use(
    express.json({
      limit: config.maxBodyBytes,
      verify: (_request, _response, buffer) => {
        try {
          validateStrictJson(buffer);
        } catch (error) {
          const invalid = error instanceof Error ? error : new Error("invalid JSON body");
          (invalid as Error & { status?: number }).status = 400;
          throw invalid;
        }
      },
    }),
  );
  const sessions = new Map<string, Session>();
  let pendingSessions = 0;

  const cleanupExpiredSessions = (): void => {
    const cutoff = Date.now() - config.sessionTtlMs;
    for (const [id, session] of sessions) {
      if (session.activeRequests === 0 && session.lastSeen < cutoff) {
        sessions.delete(id);
        void session.server.close().catch(() => undefined);
      }
    }
  };
  const cleanupTimer = setInterval(cleanupExpiredSessions, Math.min(config.sessionTtlMs, 60000));
  cleanupTimer.unref();
  app.locals.closeSessions = async (): Promise<void> => {
    clearInterval(cleanupTimer);
    const active = [...sessions.values()];
    sessions.clear();
    await Promise.all(active.map((session) => session.server.close().catch(() => undefined)));
  };

  function touch(session: Session): void {
    session.lastSeen = Date.now();
  }

  async function runSessionRequest(
    session: Session,
    response: Response,
    action: () => Promise<void>,
  ): Promise<void> {
    touch(session);
    session.activeRequests += 1;
    let released = false;
    const release = (): void => {
      if (released) return;
      released = true;
      session.activeRequests -= 1;
      touch(session);
    };
    response.once("finish", release);
    response.once("close", release);
    try {
      await action();
    } catch {
      failTransportResponse(response);
    } finally {
      release();
    }
  }

  app.get("/healthz", (_request, response) => {
    response.json({ status: "ok" });
  });

  if (config.accessJwt !== undefined) {
    app.use("/mcp", createAccessJwtMiddleware(new AccessJwtVerifier(config.accessJwt)));
  }

  app.post("/mcp", async (request, response) => {
    cleanupExpiredSessions();
    const sessionId = sessionIdOf(request);
    const existing = sessionId === undefined ? undefined : sessions.get(sessionId);
    if (existing !== undefined) {
      await runSessionRequest(existing, response, () => existing.transport.handleRequest(request, response, request.body));
      return;
    }
    if (sessionId !== undefined || !isInitializeRequest(request.body)) {
      response.status(400).json({ error: "invalid_mcp_session" });
      return;
    }
    if (sessions.size + pendingSessions >= config.maxSessions) {
      response.status(503).json({ error: "session_limit_reached" });
      return;
    }

    const transport = new StreamableHTTPServerTransport({ sessionIdGenerator: randomUUID });
    const server = createMcpServer(api);
    pendingSessions += 1;
    transport.onclose = () => {
      if (transport.sessionId !== undefined) sessions.delete(transport.sessionId);
    };
    try {
      await server.connect(transport);
      await transport.handleRequest(request, response, request.body);
      if (transport.sessionId !== undefined) {
        sessions.set(transport.sessionId, { transport, server, lastSeen: Date.now(), activeRequests: 0 });
      }
    } catch {
      try {
        failTransportResponse(response);
      } finally {
        try {
          await server.close();
        } catch {
          // Preserve the original transport failure.
        }
      }
    } finally {
      pendingSessions -= 1;
    }
  });

  const handleExistingSession = async (request: Request, response: Response): Promise<void> => {
    cleanupExpiredSessions();
    const sessionId = sessionIdOf(request);
    const session = sessionId === undefined ? undefined : sessions.get(sessionId);
    if (session === undefined) {
      response.status(400).json({ error: "invalid_mcp_session" });
      return;
    }
    await runSessionRequest(session, response, () => session.transport.handleRequest(request, response));
  };

  app.get("/mcp", handleExistingSession);
  app.delete("/mcp", handleExistingSession);
  app.use((error: unknown, _request: Request, response: Response, next: NextFunction) => {
    const status =
      typeof error === "object" && error !== null && "status" in error ? Number((error as { status?: unknown }).status) : undefined;
    if (status === 413) {
      response.status(413).json({ error: "body_too_large" });
    } else if (status !== undefined && status >= 400 && status < 500) {
      response.status(400).json({ error: "invalid_json" });
    } else {
      next(error);
    }
  });

  return app;
}

export function failTransportResponse(response: { headersSent: boolean; writableEnded: boolean; destroyed: boolean; status: (code: number) => { json: (body: unknown) => void }; destroy: () => void }): void {
  if (response.writableEnded || response.destroyed) return;
  if (response.headersSent) {
    response.destroy();
  } else {
    response.status(500).json({ error: "mcp_request_failed" });
  }
}

export async function closeAdapterSessions(app: Express): Promise<void> {
  const close = app.locals.closeSessions as (() => Promise<void>) | undefined;
  if (close !== undefined) await close();
}
