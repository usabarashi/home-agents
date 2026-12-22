import assert from "node:assert/strict";
import test from "node:test";
import { validateStrictJson } from "../src/strictJson.js";

test("accepts whitespace and nested JSON", () => {
  assert.doesNotThrow(() => validateStrictJson(Buffer.from('{ "a" : [ 1 , { "b" : true } ] }')));
});

test("rejects duplicate keys and trailing documents", () => {
  assert.throws(() => validateStrictJson(Buffer.from('{"a":1,"a":2}')), /duplicate/);
  assert.throws(() => validateStrictJson(Buffer.from('{"a":1}{"b":2}')), /single document/);
});

test("rejects invalid UTF-8 and deep nesting", () => {
  assert.throws(() => validateStrictJson(Buffer.from([0xff, 0xfe])), /invalid UTF-8/);
  assert.throws(() => validateStrictJson(Buffer.from("[".repeat(70) + "]".repeat(70))), /too deep/);
});
