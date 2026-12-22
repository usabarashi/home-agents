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

test("accepts valid escapes and numbers and rejects malformed values", () => {
  assert.doesNotThrow(() => validateStrictJson(Buffer.from('{"s":"\\u3042\\ud83d\\ude00\\n","n":-1.5e+2,"t":true,"z":null}')));
  for (const invalid of [
    '{"s":"\\ud83d"}',
    '{"s":"\\ud83d\\u0041"}',
    '{"n":01}',
    '{"n":1.}',
    '{"a":{"b":1,"b":2}}',
  ]) {
    assert.throws(() => validateStrictJson(Buffer.from(invalid)));
  }
});

test("accepts objects with many unique keys", () => {
  const entries = Array.from({ length: 500 }, (_, index) => `"k${index}":${index}`);
  assert.doesNotThrow(() => validateStrictJson(Buffer.from(`{${entries.join(",")}}`)));
});

test("counts tokens cumulatively across object properties", () => {
  const entries = Array.from({ length: 200000 }, (_, index) => `"k${index}":0`);
  assert.throws(() => validateStrictJson(Buffer.from(`{${entries.join(",")}}`)), /too many tokens/);
});
