#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

tmp="$(mktemp -d "${TMPDIR:-/tmp}/home-agents-e2e.XXXXXXXX")"
api_port="${HOME_AGENTS_E2E_API_PORT:-$((20000 + RANDOM % 10000))}"
mcp_port="${HOME_AGENTS_E2E_MCP_PORT:-$((30000 + RANDOM % 10000))}"
api_pid=""
mcp_pid=""
cleanup() {
  local status=$?
  if [ -n "$mcp_pid" ]; then kill "$mcp_pid" 2>/dev/null || true; fi
  if [ -n "$api_pid" ]; then kill "$api_pid" 2>/dev/null || true; fi
  wait "$mcp_pid" 2>/dev/null || true
  wait "$api_pid" 2>/dev/null || true
  if [ "$status" -ne 0 ]; then
    if [ -f "$tmp/api.log" ]; then tail -40 "$tmp/api.log" >&2 || true; fi
    if [ -f "$tmp/mcp.log" ]; then tail -40 "$tmp/mcp.log" >&2 || true; fi
  fi
  rm -rf "$tmp"
}
trap cleanup EXIT

workspace="$tmp/workspace"
log_root="$tmp/logs"
mkdir -p "$workspace"
pi="$tmp/pi"
printf '#!/bin/sh\nexit 0\n' > "$pi"
chmod 755 "$pi"

ensure_port_free() {
  local port="$1"
  node -e 'const net = require("node:net"); const port = Number(process.argv[1]); const server = net.createServer(); server.once("error", () => { console.error("port " + port + " is already in use"); process.exit(1); }); server.listen(port, "127.0.0.1", () => server.close(() => process.exit(0)));' "$port"
}

wait_for_http() {
  local url="$1"
  local pid="$2"
  for _ in $(seq 1 100); do
    kill -0 "$pid" 2>/dev/null || { echo "process $pid exited before $url" >&2; return 1; }
    if node -e 'fetch(process.argv[1], { signal: AbortSignal.timeout(2000) }).then((response) => process.exit(response.ok ? 0 : 1)).catch(() => process.exit(1))' "$url" >/dev/null 2>&1; then
      sleep 0.2
      kill -0 "$pid" 2>/dev/null || { echo "process $pid exited after $url" >&2; return 1; }
      return 0
    fi
    sleep 0.1
  done
  echo "timed out waiting for $url" >&2
  return 1
}

if [ ! -d mcp-adapter/node_modules ]; then
  (cd mcp-adapter && npm ci)
fi
(cd mcp-adapter && ./node_modules/.bin/tsc -p tsconfig.json)
cabal build -v0 home-agents-server
server_bin="$(cabal list-bin home-agents-server)"
ensure_port_free "$api_port"

HOME_AGENTS_WORKSPACE="$workspace" \
HOME_AGENTS_PI_PATH="$pi" \
HOME_AGENTS_LOG_ROOT="$log_root" \
HOME_AGENTS_PORT="$api_port" \
"$server_bin" >"$tmp/api.log" 2>&1 &
api_pid=$!
wait_for_http "http://127.0.0.1:$api_port/healthz" "$api_pid"

ensure_port_free "$mcp_port"

(cd mcp-adapter && exec env \
  HOME_AGENTS_API_URL="http://127.0.0.1:$api_port" \
  HOME_AGENTS_MCP_PORT="$mcp_port" \
  node dist/src/main.js >"$tmp/mcp.log" 2>&1) &
mcp_pid=$!
wait_for_http "http://127.0.0.1:$mcp_port/healthz" "$mcp_pid"

(cd mcp-adapter && node test/e2e-client.mjs "http://127.0.0.1:$mcp_port/mcp")
