import { createPublicKey, verify as verifySignature, type JsonWebKey } from "node:crypto";
import type { NextFunction, Request, RequestHandler, Response as ExpressResponse } from "express";

export interface AccessJwtConfig {
  teamDomain: string;
  audience: string;
  certsUrl: string;
}

export interface AccessJwtVerifierOptions {
  fetch?: typeof fetch;
  now?: () => number;
  cacheTtlMs?: number;
  refreshCooldownMs?: number;
  fetchTimeoutMs?: number;
}

interface AccessJwk extends JsonWebKey {
  kid?: string;
  kty: string;
  n: string;
  e: string;
  alg?: string;
  use?: string;
}

interface AccessJwtHeader {
  alg: string;
  kid?: string;
}

interface AccessJwtPayload {
  iss: string;
  aud: string | string[];
  exp: number;
  nbf?: number;
  [key: string]: unknown;
}

const supportedAlgorithms = {
  RS256: "RSA-SHA256",
  RS384: "RSA-SHA384",
  RS512: "RSA-SHA512",
} as const;

type SupportedAlgorithm = keyof typeof supportedAlgorithms;

const defaultCacheTtlMs = 5 * 60 * 1000;
const defaultRefreshCooldownMs = 30 * 1000;
const defaultFetchTimeoutMs = 5000;
const clockSkewSeconds = 30;

export class AccessJwtError extends Error {
  readonly status: 401 | 403 | 503;
  readonly code: string;

  constructor(status: 401 | 403 | 503, code: string) {
    super(code);
    this.name = "AccessJwtError";
    this.status = status;
    this.code = code;
  }
}

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

function isSupportedAlgorithm(value: unknown): value is SupportedAlgorithm {
  return typeof value === "string" && Object.prototype.hasOwnProperty.call(supportedAlgorithms, value);
}

function decodeBase64Url(segment: string): Buffer {
  if (!/^[A-Za-z0-9_-]+$/.test(segment)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  return Buffer.from(segment, "base64url");
}

function parseJsonSegment(segment: string): Record<string, unknown> {
  let parsed: unknown;
  try {
    parsed = JSON.parse(decodeBase64Url(segment).toString("utf8"));
  } catch (error) {
    if (error instanceof AccessJwtError) throw error;
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  if (!isRecord(parsed)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  return parsed;
}

function parseJwt(token: string): { header: AccessJwtHeader; payload: AccessJwtPayload; signingInput: string; signature: Buffer } {
  const parts = token.split(".");
  if (parts.length !== 3 || parts.some((part) => part.length === 0)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  const [headerSegment, payloadSegment, signatureSegment] = parts;
  const headerValue = parseJsonSegment(headerSegment);
  if (!isSupportedAlgorithm(headerValue.alg)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  if (headerValue.kid !== undefined && (typeof headerValue.kid !== "string" || headerValue.kid.length === 0)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  const header: AccessJwtHeader = {
    alg: headerValue.alg,
    ...(headerValue.kid === undefined ? {} : { kid: headerValue.kid }),
  };
  const payloadValue = parseJsonSegment(payloadSegment);
  const payload = payloadValue as AccessJwtPayload;
  return {
    header,
    payload,
    signingInput: `${headerSegment}.${payloadSegment}`,
    signature: decodeBase64Url(signatureSegment),
  };
}

function parseJwks(value: unknown): AccessJwk[] {
  if (!isRecord(value) || !Array.isArray(value.keys)) {
    throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
  }
  const keys: AccessJwk[] = [];
  for (const entry of value.keys) {
    if (!isRecord(entry)) continue;
    if (entry.kty !== "RSA") continue;
    if (typeof entry.n !== "string" || entry.n.length === 0 || typeof entry.e !== "string" || entry.e.length === 0) {
      continue;
    }
    if (entry.use !== undefined && entry.use !== "sig") continue;
    if (entry.alg !== undefined && !isSupportedAlgorithm(entry.alg)) continue;
    if (entry.kid !== undefined && (typeof entry.kid !== "string" || entry.kid.length === 0)) continue;
    keys.push({
      kty: "RSA",
      n: entry.n,
      e: entry.e,
      ...(entry.kid === undefined ? {} : { kid: entry.kid }),
      ...(entry.alg === undefined ? {} : { alg: entry.alg }),
      ...(entry.use === undefined ? {} : { use: entry.use }),
    });
  }
  if (keys.length === 0) {
    throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
  }
  return keys;
}

function normalizeIssuer(value: string): string {
  return value.replace(/\/+$/, "");
}

function validateClaims(payload: AccessJwtPayload, config: AccessJwtConfig, nowSeconds: number): void {
  if (typeof payload.iss !== "string" || normalizeIssuer(payload.iss) !== normalizeIssuer(config.teamDomain)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  const audiences = typeof payload.aud === "string" ? [payload.aud] : Array.isArray(payload.aud) ? payload.aud : null;
  if (audiences === null || audiences.some((value) => typeof value !== "string") || !audiences.includes(config.audience)) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  if (
    typeof payload.exp !== "number" ||
    !Number.isFinite(payload.exp) ||
    nowSeconds >= payload.exp + clockSkewSeconds
  ) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
  if (
    payload.nbf !== undefined &&
    (typeof payload.nbf !== "number" ||
      !Number.isFinite(payload.nbf) ||
      nowSeconds + clockSkewSeconds < payload.nbf)
  ) {
    throw new AccessJwtError(403, "access_jwt_invalid");
  }
}

export class AccessJwtVerifier {
  private readonly config: AccessJwtConfig;
  private readonly fetchImpl: typeof fetch;
  private readonly now: () => number;
  private readonly cacheTtlMs: number;
  private readonly refreshCooldownMs: number;
  private readonly fetchTimeoutMs: number;
  private keys: AccessJwk[] = [];
  private keysFetchedAt = 0;
  private lastFetchAttemptAt = 0;
  private refreshPromise: Promise<void> | undefined;

  constructor(config: AccessJwtConfig, options: AccessJwtVerifierOptions = {}) {
    this.config = {
      teamDomain: normalizeIssuer(config.teamDomain),
      audience: config.audience,
      certsUrl: config.certsUrl,
    };
    this.fetchImpl = options.fetch ?? fetch;
    this.now = options.now ?? (() => Date.now());
    this.cacheTtlMs = options.cacheTtlMs ?? defaultCacheTtlMs;
    this.refreshCooldownMs = options.refreshCooldownMs ?? defaultRefreshCooldownMs;
    this.fetchTimeoutMs = options.fetchTimeoutMs ?? defaultFetchTimeoutMs;
  }

  async verify(token: string): Promise<AccessJwtPayload> {
    const parsed = parseJwt(token);
    const key = await this.findKey(parsed.header);
    let publicKey;
    try {
      publicKey = createPublicKey({ key, format: "jwk" });
    } catch {
      throw new AccessJwtError(403, "access_jwt_invalid");
    }
    const algorithm = supportedAlgorithms[parsed.header.alg as SupportedAlgorithm];
    let valid = false;
    try {
      valid = verifySignature(algorithm, Buffer.from(parsed.signingInput, "ascii"), publicKey, parsed.signature);
    } catch {
      valid = false;
    }
    if (!valid) {
      throw new AccessJwtError(403, "access_jwt_invalid");
    }
    validateClaims(parsed.payload, this.config, Math.floor(this.now() / 1000));
    return parsed.payload;
  }

  private async findKey(header: AccessJwtHeader): Promise<AccessJwk> {
    if (this.refreshPromise !== undefined) {
      await this.refreshPromise;
      return this.requireKey(header);
    }
    const now = this.now();
    const cacheFresh = this.keys.length > 0 && now - this.keysFetchedAt < this.cacheTtlMs;
    if (cacheFresh) {
      const cached = this.selectKey(header);
      if (cached !== undefined) return cached;
      if (now - this.lastFetchAttemptAt < this.refreshCooldownMs) {
        throw new AccessJwtError(403, "access_jwt_invalid");
      }
      await this.refreshKeys();
      return this.requireKey(header);
    }
    await this.refreshKeys();
    return this.requireKey(header);
  }

  private selectKey(header: AccessJwtHeader): AccessJwk | undefined {
    const candidates = this.keys.filter((key) => {
      if (key.alg !== undefined && key.alg !== header.alg) return false;
      if (header.kid !== undefined) return key.kid === header.kid;
      return true;
    });
    if (header.kid === undefined) {
      return candidates.length === 1 ? candidates[0] : undefined;
    }
    return candidates[0];
  }

  private requireKey(header: AccessJwtHeader): AccessJwk {
    const key = this.selectKey(header);
    if (key === undefined) {
      throw new AccessJwtError(403, "access_jwt_invalid");
    }
    return key;
  }

  private async refreshKeys(): Promise<void> {
    if (this.refreshPromise !== undefined) {
      await this.refreshPromise;
      return;
    }
    const attemptAt = this.now();
    if (this.lastFetchAttemptAt > 0 && attemptAt - this.lastFetchAttemptAt < this.refreshCooldownMs) {
      throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
    }
    this.lastFetchAttemptAt = attemptAt;
    this.refreshPromise = this.fetchKeys();
    try {
      await this.refreshPromise;
    } finally {
      this.refreshPromise = undefined;
    }
  }

  private async fetchKeys(): Promise<void> {
    let response: Response;
    try {
      response = await this.fetchImpl(this.config.certsUrl, {
        headers: { accept: "application/json" },
        redirect: "error",
        signal: AbortSignal.timeout(this.fetchTimeoutMs),
      });
    } catch {
      throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
    }
    if (!response.ok) {
      throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
    }
    let body: unknown;
    try {
      body = await response.json();
    } catch {
      throw new AccessJwtError(503, "access_jwt_jwks_unavailable");
    }
    const keys = parseJwks(body);
    this.keys = keys;
    this.keysFetchedAt = this.now();
  }
}

export function createAccessJwtMiddleware(verifier: AccessJwtVerifier): RequestHandler {
  return (request: Request, response: ExpressResponse, next: NextFunction): void => {
    const header = request.headers["cf-access-jwt-assertion"];
    const token = Array.isArray(header) ? header[0] : header;
    if (token === undefined || token.trim().length === 0) {
      response.status(401).json({ error: "access_jwt_required" });
      return;
    }
    void verifier.verify(token.trim()).then(
      () => next(),
      (error: unknown) => {
        if (error instanceof AccessJwtError) {
          response.status(error.status).json({ error: error.code });
        } else {
          response.status(403).json({ error: "access_jwt_invalid" });
        }
      },
    );
  };
}
