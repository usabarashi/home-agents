#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
tmpdir="${TMPDIR:-/tmp}"; tmpdir="${tmpdir%/}"
dir="${1:-specs}"

metadir="$(mktemp -d "$tmpdir/home-agents-launch-table.XXXXXXXX")"
log="$(mktemp "$tmpdir/home-agents-launch-table-log.XXXXXXXX")"
cleanup() {
  status=$?
  if [ "$status" -ne 0 ]; then
    cat "$log" >&2
  fi
  rm -rf "$metadir"
  rm -f "$log"
  exit "$status"
}
trap cleanup EXIT

tlc \
  -config "$dir/LaunchDecisionTable.cfg" \
  -metadir "$metadir" \
  -cleanup \
  -workers 1 \
  "$dir/LaunchDecisionTable.tla" > "$log" 2>&1

node - "$log" <<'NODE'
const fs = require('fs');
const log = fs.readFileSync(process.argv[2], 'utf8');
const rows = [];
for (const line of log.split('\n')) {
  const match = line.match(/^<<(TRUE|FALSE), "([^"]+)", (TRUE|FALSE)>>$/);
  if (!match) continue;
  const accepted = match[1] === 'TRUE';
  const presence = match[2].charAt(0).toUpperCase() + match[2].slice(1);
  const remove = match[3] === 'TRUE';
  rows.push({ accepted, presence, decision: remove ? 'RemoveFinishedLaunch' : 'PreserveLaunch' });
}
const order = ['Absent', 'Present', 'Unknown'];
rows.sort((a, b) => {
  const byPresence = order.indexOf(a.presence) - order.indexOf(b.presence);
  if (byPresence !== 0) return byPresence;
  return Number(b.accepted) - Number(a.accepted);
});
if (rows.length !== 6) {
  console.error(`expected 6 decision rows, got ${rows.length}`);
  process.exit(1);
}
for (const row of rows) {
  console.log(`${row.accepted ? 'True' : 'False'} ${row.presence} ${row.decision}`);
}
NODE
