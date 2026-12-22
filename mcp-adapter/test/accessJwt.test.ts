import assert from "node:assert/strict";
import { generateKeyPairSync, sign, type KeyObject } from "node:crypto";
import { createServer } from "node:http";
import type { AddressInfo } from "node:net";
import test from "node:test";
import {
  AccessJwtError,
  AccessJwtVerifier,
  createAccessJwtMiddleware,
  type AccessJwtConfig,
} from "../src/accessJwt.js";
import { createApiClient } from "../src/apiClient.js";
import { closeAdapterSessions, createAdapterApp } from "../src/app.js";
import type { AdapterConfig } from "../src/config.js";

const nowMs = 1_700_000_000_000;
const nowSeconds = Math.floor(nowMs / 1000);

const accessConfig: AccessJwtConfig = {
  teamDomain: "https://team.cloudflareaccess.com",
  audience: "aud-123",
  certsUrl: "https://team.cloudflareaccess.com/cdn-cgi/access/certs",
};

const keyPair = generateKeyPairSync("rsa", { modulusLength: 2048 });
const otherKeyPair = generateKeyPairSync("rsa", { modulusLength: 2048 });

function publicJwk(key: KeyObject, kid: string, alg = "RS256"): Record<string, unknown> {
  const jwk = key.export({ format: "jwk" }) as Record<string, unknown>;
  return { ...jwk, kid, alg, use: "sig" };
}

const jwks = { keys: [publicJwk(keyPair.publicKey, "key-1")] };

function encode(value: unknown): string {
  return Buffer.from(JSON.stringify(value), "utf8").toString("base64url");
}

function makeToken(
  payloadOverrides: Record<string, unknown> = {},
  headerOverrides: Record<string, unknown> = {},
  signingKey: KeyObject = keyPair.privateKey,
  signingAlgorithm = "RSA-SHA256",
): string {
  const header = { alg: "RS256", typ: "JWT", kid: "key-1", ...headerOverrides };
  const payload = {
    iss: accessConfig.teamDomain,
    aud: [accessConfig.audience],
    exp: nowSeconds + 60,
    nbf: nowSeconds - 10,
    ...payloadOverrides,
  };
  const input = `${encode(header)}.${encode(payload)}`;
  const signature = sign(signingAlgorithm, Buffer.from(input, "ascii"), signingKey).toString("base64url");
  return `${input}.${signature}`;
}

function fakeFetch(responses: Array<() => Response | Promise<Response>>): typeof fetch {
  let index = 0;
  return (async () => {
    const next = responses[Math.min(index, responses.length - 1)];
    index += 1;
    return next();
  }) as typeof fetch;
}

function jsonResponse(body: unknown, status = 200): Response {
  return new Response(JSON.stringify(body), {
    status,
    headers: { "Content-Type": "application/json" },
  });
}

function verifierWith(fetchImpl: typeof fetch, now: () => number = () => nowMs): AccessJwtVerifier {
  return new AccessJwtVerifier(accessConfig, { fetch: fetchImpl, now });
}

async function expectReject(promise: Promise<unknown>, status: 401 | 403 | 503, code: string): Promise<void> {
  await assert.rejects(promise, (error: unknown) => {
    assert.ok(error instanceof AccessJwtError);
    assert.equal(error.status, status);
    assert.equal(error.code, code);
    return true;
  });
}

test("verifies a valid Cloudflare Access JWT and rejects JWKS redirects", async () => {
  let fetchCount = 0;
  let redirectMode: string | undefined;
  const countedFetch = (async (_url: string | URL | Request, init?: RequestInit) => {
    fetchCount += 1;
    redirectMode = init?.redirect;
    return jsonResponse(jwks);
  }) as typeof fetch;
  const verifier = verifierWith(countedFetch);
  const payload = await verifier.verify(makeToken());
  assert.equal(payload.iss, accessConfig.teamDomain);
  assert.deepEqual(payload.aud, [accessConfig.audience]);
  assert.equal(redirectMode, "error");
  await verifier.verify(makeToken({ aud: accessConfig.audience }));
  assert.equal(fetchCount, 1);
});

test("rejects missing or malformed token structure", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  await expectReject(verifier.verify(""), 403, "access_jwt_invalid");
  await expectReject(verifier.verify("not-a-jwt"), 403, "access_jwt_invalid");
  await expectReject(verifier.verify("a.b"), 403, "access_jwt_invalid");
  await expectReject(verifier.verify("a.b.c.d"), 403, "access_jwt_invalid");
  await expectReject(verifier.verify("!!!.e30.c2ln"), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(`${encode("not-an-object")}.e30.c2ln`), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(`${encode({ alg: "RS256" })}.!!!.c2ln`), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(`${encode({ alg: "RS256" })}.${encode({ iss: 1 })}.c2ln`), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({}, { kid: 7 })), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({}, { alg: "none" })), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({}, { alg: "HS256" })), 403, "access_jwt_invalid");
});

test("rejects invalid signatures and unknown keys", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  await expectReject(verifier.verify(makeToken({}, {}, otherKeyPair.privateKey)), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({}, { kid: "missing-key" })), 403, "access_jwt_invalid");
  const tampered = makeToken();
  const parts = tampered.split(".");
  const tamperedPayload = encode({ iss: accessConfig.teamDomain, aud: [accessConfig.audience], exp: nowSeconds + 3600 });
  await expectReject(verifier.verify(`${parts[0]}.${tamperedPayload}.${parts[2]}`), 403, "access_jwt_invalid");
});

test("validates issuer, audience, expiration, and not-before claims", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  for (const payload of [
    { iss: "https://other.cloudflareaccess.com" },
    { iss: undefined },
    { aud: ["other-audience"] },
    { aud: [] },
    { aud: 123 },
    { aud: ["aud-123", 5] },
    { aud: undefined },
    { exp: nowSeconds - 30 },
    { exp: nowSeconds - 31 },
    { exp: undefined },
    { exp: "9999999999" },
    { exp: Number.POSITIVE_INFINITY },
    { nbf: nowSeconds + 31 },
    { nbf: "1" },
    { nbf: Number.NaN },
  ]) {
    await expectReject(verifier.verify(makeToken(payload)), 403, "access_jwt_invalid");
  }
});

test("accepts exp and nbf within clock skew leeway and rejects beyond it", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  await verifier.verify(makeToken({ exp: nowSeconds - 1 }));
  await verifier.verify(makeToken({ exp: nowSeconds - 29, nbf: nowSeconds + 1 }));
  await verifier.verify(makeToken({ exp: nowSeconds + 60, nbf: nowSeconds + 30 }));
  await expectReject(verifier.verify(makeToken({ exp: nowSeconds - 30 })), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({ exp: nowSeconds - 31 })), 403, "access_jwt_invalid");
  await expectReject(verifier.verify(makeToken({ nbf: nowSeconds + 31 })), 403, "access_jwt_invalid");
});

test("accepts trailing slash issuer normalization and string audience", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  await verifier.verify(makeToken({ iss: `${accessConfig.teamDomain}/`, aud: accessConfig.audience }));
});

test("caches JWKS and refreshes after expiry or key rotation", async () => {
  let currentTime = nowMs;
  let fetchCount = 0;
  let currentJwks = jwks;
  const fetchImpl = (async () => {
    fetchCount += 1;
    return jsonResponse(currentJwks);
  }) as typeof fetch;
  const verifier = verifierWith(fetchImpl, () => currentTime);
  await verifier.verify(makeToken());
  await verifier.verify(makeToken());
  assert.equal(fetchCount, 1);

  currentJwks = { keys: [publicJwk(otherKeyPair.publicKey, "key-2")] };
  currentTime += 6 * 60 * 1000;
  const rotatedNow = Math.floor(currentTime / 1000);
  const rotatedToken = makeToken(
    { exp: rotatedNow + 60, nbf: rotatedNow - 10 },
    { kid: "key-2" },
    otherKeyPair.privateKey,
  );
  await verifier.verify(rotatedToken);
  assert.equal(fetchCount, 2);

  currentJwks = { keys: [publicJwk(keyPair.publicKey, "key-1"), publicJwk(otherKeyPair.publicKey, "key-2")] };
  currentTime += 6 * 60 * 1000;
  const refreshedNow = Math.floor(currentTime / 1000);
  await verifier.verify(makeToken({ exp: refreshedNow + 60, nbf: refreshedNow - 10 }));
  assert.equal(fetchCount, 3);
});

test("bounds unknown-key refreshes and fails closed when JWKS is unavailable", async () => {
  let currentTime = nowMs;
  let fetchCount = 0;
  const fetchImpl = (async () => {
    fetchCount += 1;
    return jsonResponse(jwks);
  }) as typeof fetch;
  const verifier = verifierWith(fetchImpl, () => currentTime);
  await verifier.verify(makeToken());
  assert.equal(fetchCount, 1);
  await expectReject(verifier.verify(makeToken({}, { kid: "unknown" })), 403, "access_jwt_invalid");
  assert.equal(fetchCount, 1);

  currentTime += 31 * 1000;
  await expectReject(verifier.verify(makeToken({}, { kid: "unknown" })), 403, "access_jwt_invalid");
  assert.equal(fetchCount, 2);

  const failingVerifier = verifierWith(
    (async () => {
      fetchCount += 1;
      throw new Error("network down");
    }) as typeof fetch,
    () => currentTime,
  );
  await expectReject(failingVerifier.verify(makeToken()), 503, "access_jwt_jwks_unavailable");
  await expectReject(failingVerifier.verify(makeToken()), 503, "access_jwt_jwks_unavailable");

  const badStatusVerifier = verifierWith(fakeFetch([() => jsonResponse({}, 500)]));
  await expectReject(badStatusVerifier.verify(makeToken()), 503, "access_jwt_jwks_unavailable");

  const badBodyVerifier = verifierWith(fakeFetch([() => new Response("not-json", { status: 200 })]));
  await expectReject(badBodyVerifier.verify(makeToken()), 503, "access_jwt_jwks_unavailable");

  const emptyJwksVerifier = verifierWith(fakeFetch([() => jsonResponse({ keys: [] })]));
  await expectReject(emptyJwksVerifier.verify(makeToken()), 503, "access_jwt_jwks_unavailable");

});

test("fails closed instead of accepting stale keys when JWKS refresh fails", async () => {
  let currentTime = nowMs;
  let fail = false;
  const fetchImpl = (async () => {
    if (fail) throw new Error("network down");
    return jsonResponse(jwks);
  }) as typeof fetch;
  const verifier = verifierWith(fetchImpl, () => currentTime);
  await verifier.verify(makeToken());
  currentTime += 6 * 60 * 1000;
  fail = true;
  const currentNow = Math.floor(currentTime / 1000);
  await expectReject(
    verifier.verify(makeToken({ exp: currentNow + 60, nbf: currentNow - 10 })),
    503,
    "access_jwt_jwks_unavailable",
  );
});

test("middleware returns 401 for missing tokens, 403 for invalid tokens, and calls next for valid tokens", async () => {
  const verifier = verifierWith(fakeFetch([() => jsonResponse(jwks)]));
  const middleware = createAccessJwtMiddleware(verifier);

  async function invoke(headers: Record<string, string | string[] | undefined>): Promise<{
    status: number;
    body?: unknown;
    next: boolean;
  }> {
    return await new Promise((resolve) => {
      let status = 200;
      let body: unknown;
      const response = {
        status(code: number) {
          status = code;
          return {
            json(value: unknown) {
              body = value;
              resolve({ status, body, next: false });
            },
          };
        },
      };
      middleware({ headers } as never, response as never, () => resolve({ status, next: true }));
    });
  }

  assert.deepEqual(await invoke({}), { status: 401, body: { error: "access_jwt_required" }, next: false });
  assert.deepEqual(await invoke({ "cf-access-jwt-assertion": "  " }), {
    status: 401,
    body: { error: "access_jwt_required" },
    next: false,
  });
  assert.deepEqual(await invoke({ "cf-access-jwt-assertion": "not-a-jwt" }), {
    status: 403,
    body: { error: "access_jwt_invalid" },
    next: false,
  });
  assert.deepEqual(await invoke({ "cf-access-jwt-assertion": makeToken() }), { status: 200, next: true });
});

test("adapter enforces Cloudflare Access JWT on /mcp while keeping /healthz public", async () => {
  const jwksServer = createServer((_request, response) => {
    response.setHeader("Content-Type", "application/json");
    response.end(JSON.stringify(jwks));
  });
  jwksServer.listen(0, "127.0.0.1");
  await new Promise<void>((resolve) => jwksServer.once("listening", resolve));
  const jwksPort = (jwksServer.address() as AddressInfo).port;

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
    accessJwt: {
      teamDomain: accessConfig.teamDomain,
      audience: accessConfig.audience,
      certsUrl: `http://127.0.0.1:${jwksPort}/certs`,
    },
  };
  const api = createApiClient(config, (async () => jsonResponse({}, 500)) as typeof fetch);
  const app = createAdapterApp(config, api);
  const server = app.listen(0, "127.0.0.1");
  await new Promise<void>((resolve) => server.once("listening", resolve));
  const port = (server.address() as AddressInfo).port;
  const base = `http://127.0.0.1:${port}`;
  const initializeBody = JSON.stringify({
    jsonrpc: "2.0",
    id: 1,
    method: "initialize",
    params: {
      protocolVersion: "2025-06-18",
      capabilities: {},
      clientInfo: { name: "access-test", version: "0.1.0" },
    },
  });
  const mcpHeaders = {
    "Content-Type": "application/json",
    Accept: "application/json, text/event-stream",
  };
  const now = Math.floor(Date.now() / 1000);
  const validToken = (() => {
    const header = { alg: "RS256", typ: "JWT", kid: "key-1" };
    const payload = {
      iss: accessConfig.teamDomain,
      aud: [accessConfig.audience],
      exp: now + 300,
      nbf: now - 60,
    };
    const input = `${encode(header)}.${encode(payload)}`;
    const signature = sign("RSA-SHA256", Buffer.from(input, "ascii"), keyPair.privateKey).toString("base64url");
    return `${input}.${signature}`;
  })();
  const invalidToken = (() => {
    const header = { alg: "RS256", typ: "JWT", kid: "key-1" };
    const payload = {
      iss: accessConfig.teamDomain,
      aud: [accessConfig.audience],
      exp: now + 300,
    };
    const input = `${encode(header)}.${encode(payload)}`;
    const signature = sign("RSA-SHA256", Buffer.from(input, "ascii"), otherKeyPair.privateKey).toString("base64url");
    return `${input}.${signature}`;
  })();

  try {
    const health = await fetch(`${base}/healthz`);
    assert.equal(health.status, 200);

    for (const method of ["POST", "GET", "DELETE"] as const) {
      const baseInit: RequestInit =
        method === "POST" ? { method, headers: mcpHeaders, body: initializeBody } : { method };

      const missing = await fetch(`${base}/mcp`, baseInit);
      assert.equal(missing.status, 401);
      assert.deepEqual(await missing.json(), { error: "access_jwt_required" });

      const invalid = await fetch(`${base}/mcp`, {
        ...baseInit,
        headers: { ...mcpHeaders, "Cf-Access-Jwt-Assertion": invalidToken },
      });
      assert.equal(invalid.status, 403);
      assert.deepEqual(await invalid.json(), { error: "access_jwt_invalid" });
    }

    for (const method of ["GET", "DELETE"] as const) {
      const authed = await fetch(`${base}/mcp`, {
        method,
        headers: { "Cf-Access-Jwt-Assertion": validToken },
      });
      assert.equal(authed.status, 400);
      assert.deepEqual(await authed.json(), { error: "invalid_mcp_session" });
    }

    const valid = await fetch(`${base}/mcp`, {
      method: "POST",
      headers: { ...mcpHeaders, "Cf-Access-Jwt-Assertion": validToken },
      body: initializeBody,
    });
    assert.equal(valid.status, 200);
    assert.match(await valid.text(), /serverInfo/);
  } finally {
    try {
      await closeAdapterSessions(app);
    } finally {
      try {
        await new Promise<void>((resolve, reject) => server.close((error) => (error ? reject(error) : resolve())));
      } finally {
        await new Promise<void>((resolve, reject) => jwksServer.close((error) => (error ? reject(error) : resolve())));
      }
    }
  }
});
