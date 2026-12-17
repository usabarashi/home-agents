#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

base="${TMPDIR:-/tmp}"
base="${base%/}"
tmp="$(mktemp -d "$base/home-agents-startup-mutations.XXXXXXXX")"
trap 'rm -rf "$tmp"' EXIT

mutate() {
  local name="$1"
  local from="$2"
  local to="$3"
  local expected="$4"
  mkdir -p "$tmp/$name"
  node - "$tmp/$name/RepositoryStartup.tla" "$from" "$to" <<'NODE'
const fs = require('fs');
const out = process.argv[2];
const from = process.argv[3];
const to = process.argv[4];
const src = fs.readFileSync('specs/RepositoryStartup.tla', 'utf8');
if (!src.includes(from)) throw new Error(`mutation anchor not found: ${from}`);
fs.writeFileSync(out, src.replace(from, to));
NODE
  cp specs/RepositoryStartup.cfg "$tmp/$name/RepositoryStartup.cfg"
  if tlc \
    -config "$tmp/$name/RepositoryStartup.cfg" \
    -metadir "$tmp/$name/metadir" \
    -cleanup \
    -workers 1 \
    "$tmp/$name/RepositoryStartup.tla" > "$tmp/$name.log" 2>&1
  then
    echo "$name mutation was not detected" >&2
    exit 1
  fi
  grep -Fq "Error: Invariant $expected is violated." "$tmp/$name.log" || {
    echo "$name mutation did not fail on $expected" >&2
    cat "$tmp/$name.log" >&2
    exit 1
  }
}

baseline="$(mktemp -d "$base/home-agents-startup-baseline.XXXXXXXX")"
trap 'rm -rf "$tmp" "$baseline"' EXIT
if ! tlc \
  -config specs/RepositoryStartup.cfg \
  -metadir "$baseline/metadir" \
  -cleanup \
  -workers 1 \
  specs/RepositoryStartup.tla > "$baseline/tlc.log" 2>&1
then
  echo "baseline model failed" >&2
  cat "$baseline/tlc.log" >&2
  exit 1
fi

mutate \
  "slot-leak" \
  "  /\\ phase' = [phase EXCEPT ![r] = \"prepared\"]
  /\\ checkout' = [checkout EXCEPT ![r] = \"request\"]
  /\\ slot' = 0" \
  "  /\\ phase' = [phase EXCEPT ![r] = \"prepared\"]
  /\\ checkout' = [checkout EXCEPT ![r] = \"request\"]
  /\\ slot' = slot" \
  "SlotAccounting"

mutate \
  "shutdown-with-startup" \
  "  /\\ \\A r \\in Requests : phase[r] \\in {\"idle\", \"failed\"}
  /\\ slot = 0" \
  "  /\\ TRUE" \
  "ShutdownSafe"

mutate \
  "missing-owner-transfer" \
  "  /\\ checkout' = [checkout EXCEPT ![r] = \"runner\"]" \
  "  /\\ checkout' = checkout" \
  "CheckoutOwner"

echo "mutation checks passed: slot-leak, shutdown-with-startup, missing-owner-transfer"
