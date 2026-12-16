#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
tmpdir="${TMPDIR:-/tmp}"; tmpdir="${tmpdir%/}"

tmp=""
mutated_dir=""
mutated_trace=""
broken_dir=""
broken_out=""
broken_err=""
cleanup() {
  rm -rf "$mutated_dir" "$broken_dir"
  rm -f "$tmp" "$mutated_trace" "$broken_out" "$broken_err"
}
trap cleanup EXIT

tmp="$(mktemp "$tmpdir/home-agents-launch-recovery-trace.XXXXXXXX")"
mutated_dir="$(mktemp -d "$tmpdir/home-agents-launch-recovery-specs.XXXXXXXX")"
mutated_trace="$(mktemp "$tmpdir/home-agents-launch-recovery-mutated.XXXXXXXX")"

bash scripts/generate-launch-recovery-trace.sh > "$tmp"
diff -u specs/LaunchRecovery.trace "$tmp"

cp specs/*.tla specs/*.cfg "$mutated_dir/"
sed -i.bak 's/p = "absent"/p = "present"/' "$mutated_dir/LaunchPolicy.tla"
rm -f "$mutated_dir/LaunchPolicy.tla.bak"
bash scripts/generate-launch-recovery-trace.sh "$mutated_dir" > "$mutated_trace"

broken_dir="$(mktemp -d "$tmpdir/home-agents-launch-broken.XXXXXXXX")"
broken_out="$(mktemp "$tmpdir/home-agents-launch-broken-out.XXXXXXXX")"
broken_err="$(mktemp "$tmpdir/home-agents-launch-broken-err.XXXXXXXX")"
cp specs/*.tla specs/*.cfg "$broken_dir/"
rm -f "$broken_dir/LaunchPolicy.tla"
if bash scripts/generate-launch-recovery-trace.sh "$broken_dir" > "$broken_out" 2> "$broken_err"; then
  echo "broken policy unexpectedly generated a table" >&2
  exit 1
fi
[ ! -s "$broken_out" ]
grep -q "Error" "$broken_err"
set +e
diff -q specs/LaunchRecovery.trace "$mutated_trace" >/dev/null
status=$?
set -e
if [ "$status" -ne 1 ]; then
  echo "mutation diff did not report a difference (status $status)" >&2
  exit 1
fi
