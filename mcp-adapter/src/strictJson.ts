const maxDepth = 64;
const maxTokens = 200000;
const maxKeyLength = 1024;

interface ParseState {
  readonly index: number;
  readonly tokens: number;
}

export function validateStrictJson(body: Buffer): void {
  let text: string;
  try {
    text = new TextDecoder("utf-8", { fatal: true }).decode(body);
  } catch {
    throw new Error("invalid UTF-8 JSON body");
  }
  const documentEnd = parseDocument(text);
  if (documentEnd.index !== text.length) {
    throw new Error("JSON body must contain a single document");
  }
}

function parseDocument(text: string): ParseState {
  const afterWhitespace = skipWhitespace(text, 0);
  const afterValue = parseValue(text, { index: afterWhitespace, tokens: 0 }, 0);
  return { index: skipWhitespace(text, afterValue.index), tokens: afterValue.tokens };
}

function parseValue(text: string, state: ParseState, depth: number): ParseState {
  if (depth > maxDepth) throw new Error("JSON nesting is too deep");
  const tokens = state.tokens + 1;
  if (tokens > maxTokens) throw new Error("JSON body has too many tokens");
  const index = skipWhitespace(text, state.index);
  const char = text[index];
  if (char === undefined) throw new Error("unexpected end of JSON");
  if (char === "{") return parseObject(text, { index, tokens }, depth);
  if (char === "[") return parseArray(text, { index, tokens }, depth);
  if (char === "\"") return { index: scanString(text, index), tokens };
  if (char === "-" || (char >= "0" && char <= "9")) {
    return { index: scanNumber(text, index), tokens };
  }
  for (const literal of ["true", "false", "null"]) {
    if (text.startsWith(literal, index)) {
      return { index: index + literal.length, tokens };
    }
  }
  throw new Error("invalid JSON value");
}

function parseObject(text: string, state: ParseState, depth: number): ParseState {
  const start = skipWhitespace(text, state.index + 1);
  if (text[start] === "}") return { index: start + 1, tokens: state.tokens };
  let index = start;
  let tokens = state.tokens;
  const seen = new Set<string>();
  for (;;) {
    index = skipWhitespace(text, index);
    if (text[index] !== "\"") throw new Error("expected JSON object key");
    const keyEnd = scanString(text, index);
    const key = JSON.parse(text.slice(index, keyEnd)) as string;
    if (key.length > maxKeyLength) throw new Error("JSON object key is too large");
    if (seen.has(key)) throw new Error("duplicate JSON object key");
    seen.add(key);
    index = skipWhitespace(text, keyEnd);
    if (text[index] !== ":") throw new Error("expected ':' after JSON key");
    const afterValue = parseValue(text, { index: index + 1, tokens }, depth + 1);
    tokens = afterValue.tokens;
    index = skipWhitespace(text, afterValue.index);
    const next = text[index];
    if (next === ",") {
      index += 1;
      continue;
    }
    if (next === "}") return { index: index + 1, tokens };
    throw new Error("expected ',' or '}' in JSON object");
  }
}

function parseArray(text: string, state: ParseState, depth: number): ParseState {
  const start = skipWhitespace(text, state.index + 1);
  if (text[start] === "]") return { index: start + 1, tokens: state.tokens };
  let index = start;
  let tokens = state.tokens;
  for (;;) {
    const afterValue = parseValue(text, { index, tokens }, depth + 1);
    index = skipWhitespace(text, afterValue.index);
    tokens = afterValue.tokens;
    const next = text[index];
    if (next === ",") {
      index += 1;
      continue;
    }
    if (next === "]") return { index: index + 1, tokens };
    throw new Error("expected ',' or ']' in JSON array");
  }
}

function scanString(text: string, start: number): number {
  let index = start + 1;
  while (index < text.length) {
    const char = text[index];
    if (char === "\"") return index + 1;
    if (char === "\\") {
      index = scanEscape(text, index + 1);
      continue;
    }
    if (char.charCodeAt(0) < 0x20) throw new Error("control character in JSON string");
    index += 1;
  }
  throw new Error("unterminated JSON string");
}

function scanEscape(text: string, index: number): number {
  const next = text[index];
  if (next === undefined) throw new Error("unterminated JSON escape");
  if ("\"\\/bfnrt".includes(next)) return index + 1;
  if (next !== "u") throw new Error("invalid JSON escape");
  const high = readHex4(text, index + 1);
  if (high.value >= 0xd800 && high.value <= 0xdbff) {
    if (text[high.index] !== "\\" || text[high.index + 1] !== "u") {
      throw new Error("unpaired surrogate in JSON string");
    }
    const low = readHex4(text, high.index + 2);
    if (low.value < 0xdc00 || low.value > 0xdfff) throw new Error("invalid surrogate pair in JSON string");
    return low.index;
  }
  if (high.value >= 0xdc00 && high.value <= 0xdfff) throw new Error("unpaired surrogate in JSON string");
  return high.index;
}

function readHex4(text: string, index: number): { index: number; value: number } {
  const raw = text.slice(index, index + 4);
  if (raw.length !== 4 || !/^[0-9a-fA-F]{4}$/.test(raw)) throw new Error("invalid unicode escape");
  return { index: index + 4, value: Number.parseInt(raw, 16) };
}

function scanNumber(text: string, index: number): number {
  const pattern = /-?(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?/y;
  pattern.lastIndex = index;
  const match = pattern.exec(text);
  if (match === null || match.index !== index || match[0].length === 0) throw new Error("invalid JSON number");
  return index + match[0].length;
}

function skipWhitespace(text: string, start: number): number {
  let index = start;
  while (index < text.length && " \t\r\n".includes(text[index])) index += 1;
  return index;
}
