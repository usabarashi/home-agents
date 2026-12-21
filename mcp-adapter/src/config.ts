import type { AccessJwtConfig } from "./accessJwt.js";

export interface AdapterConfig {
  apiUrl: string;
  apiTimeoutMs: number;
  startTimeoutMs: number;
  clientLabel: string;
  host: string;
  port: number;
  allowedHosts: string[];
  sessionTtlMs: number;
  maxSessions: number;
  maxBodyBytes: number;
  accessJwt?: AccessJwtConfig;
}

function readInt(name: string, fallback: number, env: NodeJS.ProcessEnv): number {
  const raw = env[name];
  if (raw === undefined || raw.trim() === "") return fallback;
  const value = Number(raw);
  if (!Number.isInteger(value) || value <= 0) {
    throw new Error(`${name} must be a positive integer`);
  }
  return value;
}

function readTimeoutMs(name: string, fallback: number, env: NodeJS.ProcessEnv): number {
  const value = readInt(name, fallback, env);
  if (value > 2147483647) {
    throw new Error(`${name} must not exceed 2147483647`);
  }
  return value;
}

function readPort(name: string, fallback: number, env: NodeJS.ProcessEnv): number {
  const value = readInt(name, fallback, env);
  if (value > 65535) {
    throw new Error(`${name} must be between 1 and 65535`);
  }
  return value;
}

function parseTeamDomain(name: string, raw: string): string {
  const value = raw.trim();
  if (value.length === 0 || /\p{Cc}|\s/u.test(value)) {
    throw new Error(`${name} must be an HTTPS origin without whitespace`);
  }
  let url: URL;
  try {
    url = new URL(value.includes("://") ? value : `https://${value}`);
  } catch {
    throw new Error(`${name} must be an HTTPS origin`);
  }
  if (
    url.protocol !== "https:" ||
    url.username !== "" ||
    url.password !== "" ||
    url.pathname !== "/" ||
    url.search !== "" ||
    url.hash !== "" ||
    url.hostname.length === 0
  ) {
    throw new Error(`${name} must be an HTTPS origin without a path, userinfo, query, or fragment`);
  }
  return url.origin;
}

function parseHttpsUrl(name: string, raw: string): string {
  const value = raw.trim();
  if (value.length === 0 || /\p{Cc}|\s/u.test(value)) {
    throw new Error(`${name} must be an HTTPS URL without whitespace`);
  }
  let url: URL;
  try {
    url = new URL(value);
  } catch {
    throw new Error(`${name} must be an HTTPS URL`);
  }
  if (
    url.protocol !== "https:" ||
    url.username !== "" ||
    url.password !== "" ||
    url.hostname.length === 0 ||
    url.hash !== ""
  ) {
    throw new Error(`${name} must be an HTTPS URL without userinfo or fragment`);
  }
  return url.toString();
}

function readAccessJwtConfig(env: NodeJS.ProcessEnv): AccessJwtConfig | undefined {
  const teamDomainRaw = (env.HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN ?? "").trim();
  const audienceRaw = (env.HOME_AGENTS_MCP_ACCESS_AUD ?? "").trim();
  const certsUrlRaw = (env.HOME_AGENTS_MCP_ACCESS_CERTS_URL ?? "").trim();
  if (teamDomainRaw === "" && audienceRaw === "" && certsUrlRaw === "") return undefined;
  if (teamDomainRaw === "") {
    throw new Error("HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN is required when Cloudflare Access JWT verification is configured");
  }
  if (audienceRaw === "") {
    throw new Error("HOME_AGENTS_MCP_ACCESS_AUD is required when Cloudflare Access JWT verification is configured");
  }
  if (/\p{Cc}/u.test(audienceRaw)) {
    throw new Error("HOME_AGENTS_MCP_ACCESS_AUD must not contain control characters");
  }
  const teamDomain = parseTeamDomain("HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN", teamDomainRaw);
  const certsUrl =
    certsUrlRaw === ""
      ? `${teamDomain}/cdn-cgi/access/certs`
      : parseHttpsUrl("HOME_AGENTS_MCP_ACCESS_CERTS_URL", certsUrlRaw);
  return { teamDomain, audience: audienceRaw, certsUrl };
}

export function loadConfig(env: NodeJS.ProcessEnv = process.env): AdapterConfig {
  const apiUrl = (env.HOME_AGENTS_API_URL ?? "http://127.0.0.1:8080").replace(/\/+$/, "");
  const clientLabel = env.HOME_AGENTS_CLIENT_LABEL ?? "mcp-adapter";
  if (clientLabel.length === 0 || [...clientLabel].length > 64 || /\p{Cc}/u.test(clientLabel)) {
    throw new Error("HOME_AGENTS_CLIENT_LABEL must be 1-64 characters without control characters");
  }
  const allowedHosts = (env.HOME_AGENTS_MCP_ALLOWED_HOSTS ?? "")
    .split(",")
    .map((value) => value.trim())
    .filter((value) => value.length > 0);
  const host = env.HOME_AGENTS_MCP_HOST ?? "127.0.0.1";
  const normalizedHosts = allowedHosts.map((value) => {
    if (/\p{Cc}/u.test(value)) {
      throw new Error("HOME_AGENTS_MCP_ALLOWED_HOSTS must not contain control characters");
    }
    try {
      return new URL(`http://${value}`).hostname;
    } catch {
      throw new Error(`HOME_AGENTS_MCP_ALLOWED_HOSTS contains an invalid host: ${value}`);
    }
  });
  const loopback = ["127.0.0.1", "localhost", "::1", "[::1]"].includes(host);
  if (!loopback && normalizedHosts.length === 0) {
    throw new Error("HOME_AGENTS_MCP_ALLOWED_HOSTS is required for a non-loopback MCP bind");
  }
  const accessJwt = readAccessJwtConfig(env);
  return {
    apiUrl,
    apiTimeoutMs: readTimeoutMs("HOME_AGENTS_API_TIMEOUT_MS", 10000, env),
    startTimeoutMs: readTimeoutMs("HOME_AGENTS_START_TIMEOUT_MS", 180000, env),
    clientLabel,
    host,
    port: readPort("HOME_AGENTS_MCP_PORT", 8090, env),
    allowedHosts: normalizedHosts,
    sessionTtlMs: readInt("HOME_AGENTS_MCP_SESSION_TTL_MS", 300000, env),
    maxSessions: readInt("HOME_AGENTS_MCP_MAX_SESSIONS", 100, env),
    maxBodyBytes: readInt("HOME_AGENTS_MCP_MAX_BODY_BYTES", 16 * 1024 * 1024, env),
    ...(accessJwt === undefined ? {} : { accessJwt }),
  };
}
