#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
helper="$(cd backend && cabal list-bin home-agents-container-helper)"
tmp="$(mktemp -d "${TMPDIR:-/tmp}/home-agents-helper-env.XXXXXXXX")"
trap 'rm -rf "$tmp"' EXIT

base=(
  "HOME_AGENTS_HELPER_SOCKET=$tmp/helper.sock"
  HOME_AGENTS_HELPER_UID=1001
  HOME_AGENTS_HELPER_GID=1001
  HOME_AGENTS_HELPER_WORKSPACE_ROOT=/var/lib/home-agents/workspace
  HOME_AGENTS_HELPER_ROOTFS=/nix/store/rootfs
  HOME_AGENTS_HELPER_PI=/sw/bin/fake-pi
  HOME_AGENTS_HELPER_MODEL=test/model
  HOME_AGENTS_HELPER_STORE=/nix/store
  HOME_AGENTS_HELPER_TIMEOUT_SECONDS=1
)

cd "$tmp"

for name in SOCKET WORKSPACE_ROOT ROOTFS PI STORE PI_SETTINGS AGENTS_MD; do
  status=0
  timeout -k 1s 5s env "${base[@]}" "HOME_AGENTS_HELPER_${name}=./relative" "$helper" 2>"$tmp/err" || status=$?
  if [ "$status" -ne 1 ]; then
    echo "helper failed with status $status for relative $name" >&2
    exit 1
  fi
  grep -F "HOME_AGENTS_HELPER_${name}: path must be absolute" "$tmp/err" >/dev/null
done

status=0
timeout -k 1s 5s env "${base[@]}" HOME_AGENTS_HELPER_MODEL= "$helper" 2>"$tmp/err" || status=$?
[ "$status" -eq 1 ]
grep -F "HOME_AGENTS_HELPER_MODEL: model must not be empty" "$tmp/err" >/dev/null

status=0
timeout -k 1s 5s env "${base[@]}" HOME_AGENTS_HELPER_SOCKET=/var/lib/../helper.sock "$helper" 2>"$tmp/err" || status=$?
[ "$status" -eq 1 ]
grep -F "HOME_AGENTS_HELPER_SOCKET: path must not contain .." "$tmp/err" >/dev/null

for invalid_uid in 0 1000; do
  status=0
  timeout -k 1s 5s env "${base[@]}" HOME_AGENTS_HELPER_UID="$invalid_uid" "$helper" 2>"$tmp/err" || status=$?
  [ "$status" -eq 1 ]
  grep -F "HOME_AGENTS_HELPER_UID and HOME_AGENTS_HELPER_GID must not be 0 or 1000" "$tmp/err" >/dev/null
done

status=0
timeout -k 1s 5s env "${base[@]}" HOME_AGENTS_HELPER_CPU=0 "$helper" 2>"$tmp/err" || status=$?
[ "$status" -eq 1 ]
grep -F "HOME_AGENTS_HELPER_CPU: HOME_AGENTS_HELPER_CPU must be between 1 and 65536" "$tmp/err" >/dev/null

echo "helper path validation passed"
