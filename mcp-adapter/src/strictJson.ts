const maxDepth = 64;
const maxTokens = 200000;
const maxKeyLength = 1024;
const numberPattern = /-?(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?/y;

export function validateStrictJson(body: Buffer): void {
  let text: string;
  try {
    text = new TextDecoder("utf-8", { fatal: true }).decode(body);
  } catch {
    throw new Error("invalid UTF-8 JSON body");
  }
  const parser = new Parser(text);
  parser.parseDocument();
}

class Parser {
  private index = 0;
  private tokens = 0;
  constructor(private readonly text: string) {}

  parseDocument(): void {
    this.skipWhitespace();
    this.parseValue(0);
    this.skipWhitespace();
    if (this.index !== this.text.length) {
      throw new Error("JSON body must contain a single document");
    }
  }

  private parseValue(depth: number): void {
    if (depth > maxDepth) throw new Error("JSON nesting is too deep");
    if (++this.tokens > maxTokens) throw new Error("JSON body has too many tokens");
    this.skipWhitespace();
    const char = this.text[this.index];
    if (char === undefined) throw new Error("unexpected end of JSON");
    if (char === "{") return this.parseObject(depth);
    if (char === "[") return this.parseArray(depth);
    if (char === "\"") {
      this.scanString();
      return;
    }
    if (char === "-" || (char >= "0" && char <= "9")) return this.scanNumber();
    for (const literal of ["true", "false", "null"]) {
      if (this.text.startsWith(literal, this.index)) {
        this.index += literal.length;
        return;
      }
    }
    throw new Error("invalid JSON value");
  }

  private parseObject(depth: number): void {
    this.index += 1;
    this.skipWhitespace();
    if (this.text[this.index] === "}") {
      this.index += 1;
      return;
    }
    const seen = new Set<string>();
    for (;;) {
      this.skipWhitespace();
      if (this.text[this.index] !== "\"") throw new Error("expected JSON object key");
      const keyStart = this.index;
      this.scanString();
      const key = JSON.parse(this.text.slice(keyStart, this.index)) as string;
      if (key.length > maxKeyLength) throw new Error("JSON object key is too large");
      if (seen.has(key)) throw new Error("duplicate JSON object key");
      seen.add(key);
      this.skipWhitespace();
      if (this.text[this.index] !== ":") throw new Error("expected ':' after JSON key");
      this.index += 1;
      this.parseValue(depth + 1);
      this.skipWhitespace();
      const next = this.text[this.index];
      if (next === ",") {
        this.index += 1;
        continue;
      }
      if (next === "}") {
        this.index += 1;
        return;
      }
      throw new Error("expected ',' or '}' in JSON object");
    }
  }

  private parseArray(depth: number): void {
    this.index += 1;
    this.skipWhitespace();
    if (this.text[this.index] === "]") {
      this.index += 1;
      return;
    }
    for (;;) {
      this.parseValue(depth + 1);
      this.skipWhitespace();
      const next = this.text[this.index];
      if (next === ",") {
        this.index += 1;
        continue;
      }
      if (next === "]") {
        this.index += 1;
        return;
      }
      throw new Error("expected ',' or ']' in JSON array");
    }
  }

  private scanString(): void {
    this.index += 1;
    while (this.index < this.text.length) {
      const char = this.text[this.index];
      if (char === "\"") {
        this.index += 1;
        return;
      }
      if (char === "\\") {
        this.index += 1;
        this.scanEscape();
        continue;
      }
      if (char.charCodeAt(0) < 0x20) throw new Error("control character in JSON string");
      this.index += 1;
    }
    throw new Error("unterminated JSON string");
  }

  private scanEscape(): void {
    const next = this.text[this.index];
    if (next === undefined) throw new Error("unterminated JSON escape");
    if ("\"\\/bfnrt".includes(next)) {
      this.index += 1;
      return;
    }
    if (next === "u") {
      this.index += 1;
      const high = this.readHex4();
      if (high >= 0xd800 && high <= 0xdbff) {
        if (this.text[this.index] !== "\\" || this.text[this.index + 1] !== "u") {
          throw new Error("unpaired surrogate in JSON string");
        }
        this.index += 2;
        const low = this.readHex4();
        if (low < 0xdc00 || low > 0xdfff) throw new Error("invalid surrogate pair in JSON string");
        return;
      }
      if (high >= 0xdc00 && high <= 0xdfff) throw new Error("unpaired surrogate in JSON string");
      return;
    }
    throw new Error("invalid JSON escape");
  }

  private readHex4(): number {
    const raw = this.text.slice(this.index, this.index + 4);
    if (raw.length !== 4 || !/^[0-9a-fA-F]{4}$/.test(raw)) throw new Error("invalid unicode escape");
    this.index += 4;
    return Number.parseInt(raw, 16);
  }

  private scanNumber(): void {
    numberPattern.lastIndex = this.index;
    const match = numberPattern.exec(this.text);
    if (match === null || match.index !== this.index || match[0].length === 0) throw new Error("invalid JSON number");
    this.index += match[0].length;
  }

  private skipWhitespace(): void {
    while (this.index < this.text.length && " \t\r\n".includes(this.text[this.index])) this.index += 1;
  }
}
