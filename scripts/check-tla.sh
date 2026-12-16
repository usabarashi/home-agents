#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

config="${1:-specs/TaskStateMachine.cfg}"
metadir="$(mktemp -d "${TMPDIR:-/tmp}/home-agents-tlc.XXXXXXXX")"
trap 'rm -rf "$metadir"' EXIT

tlc \
  -config "$config" \
  -metadir "$metadir" \
  -cleanup \
  -workers 1 \
  specs/TaskStateMachine.tla
