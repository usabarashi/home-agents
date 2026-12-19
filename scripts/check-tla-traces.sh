#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

tmpdir="${TMPDIR:-/tmp}"
tmpdir="${tmpdir%/}"
tmp="$(mktemp -d "$tmpdir/home-agents-tla-traces.XXXXXXXX")"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp"

tlc \
  -config specs/TaskStateMachine.small.cfg \
  -metadir "$tmp/metadir" \
  -cleanup \
  -workers 1 \
  -dump dot,actionlabels "$tmp/graph.dot" \
  specs/TaskStateMachine.tla

node scripts/tla-dot-traces.js "$tmp/graph.dot" > "$tmp/traces.jsonl"
if [ -n "${TRACE_REPLAY:-}" ]; then
  "$TRACE_REPLAY" "$tmp/traces.jsonl"
else
  cabal run -v0 trace-replay -- "$tmp/traces.jsonl"
fi
