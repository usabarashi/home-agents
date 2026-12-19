#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

tmpdir="${TMPDIR:-/tmp}"
tmpdir="${tmpdir%/}"
tmp="$(mktemp -d "$tmpdir/home-agents-tla-mutations.XXXXXXXX")"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/queued" "$tmp/terminal"

node - "$tmp/queued/TaskStateMachine.tla" <<'NODE'
const fs = require('fs');
const out = process.argv[2];
const src = fs.readFileSync('specs/TaskStateMachine.tla', 'utf8');
const start = src.indexOf('HostRestart(t) ==');
const end = src.indexOf('Resume(t) ==');
if (start < 0 || end < 0) throw new Error('HostRestart block not found');
const bug = `HostRestart(t) ==
  /\\ current[t] > 0
  /\\ state[t][current[t]] \\in {"queued", "starting", "running", "cancelling"}
  /\\ state' = [state EXCEPT ![t] = [state[t] EXCEPT ![current[t]] = "interrupted"]]
  /\\ finished' = [finished EXCEPT ![t] = [finished[t] EXCEPT ![current[t]] = TRUE]]
  /\\ started' = [started EXCEPT ![t] = [started[t] EXCEPT ![current[t]] = TRUE]]
  /\\ UNCHANGED <<current, cancelRequested>>

`;
fs.writeFileSync(out, src.slice(0, start) + bug + src.slice(end));
NODE
cp specs/TaskStateMachine.small.cfg "$tmp/queued/TaskStateMachine.cfg"

if tlc \
  -config "$tmp/queued/TaskStateMachine.cfg" \
  -metadir "$tmp/queued/metadir" \
  -cleanup \
  -workers 1 \
  "$tmp/queued/TaskStateMachine.tla" > "$tmp/queued.log" 2>&1
then
  echo "queued-to-interrupted mutation was not detected" >&2
  exit 1
fi

grep -Fq 'Error: Action property NoQueuedInterruptStable is violated.' "$tmp/queued.log" || {
  echo "queued mutation did not fail on NoQueuedInterruptStable" >&2
  cat "$tmp/queued.log" >&2
  exit 1
}

node - "$tmp/terminal/TaskStateMachine.tla" <<'NODE'
const fs = require('fs');
const out = process.argv[2];
let src = fs.readFileSync('specs/TaskStateMachine.tla', 'utf8');
const oldText = `  /\\ state' = [state EXCEPT ![t] =
       [state[t] EXCEPT ![current[t] + 1] = "queued"]]`;
const newText = `  /\\ state' = [state EXCEPT ![t] =
       [state[t] EXCEPT ![current[t]] = "failed", ![current[t] + 1] = "queued"]]`;
if (!src.includes(oldText)) throw new Error('Resume state update not found');
fs.writeFileSync(out, src.replace(oldText, newText));
NODE
cp specs/TaskStateMachine.small.cfg "$tmp/terminal/TaskStateMachine.cfg"

if tlc \
  -config "$tmp/terminal/TaskStateMachine.cfg" \
  -metadir "$tmp/terminal/metadir" \
  -cleanup \
  -workers 1 \
  "$tmp/terminal/TaskStateMachine.tla" > "$tmp/terminal.log" 2>&1
then
  echo "terminal-rewrite mutation was not detected" >&2
  exit 1
fi

grep -Fq 'Error: Action property TerminalStable is violated.' "$tmp/terminal.log" || {
  echo "terminal mutation did not fail on TerminalStable" >&2
  cat "$tmp/terminal.log" >&2
  exit 1
}

echo "mutation checks passed: NoQueuedInterruptStable, TerminalStable"
