#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

base="${TMPDIR:-/tmp}"
base="${base%/}"
metadir="$(mktemp -d "$base/home-agents-startup-tlc.XXXXXXXX")"
trap 'rm -rf "$metadir"' EXIT

tlc \
  -config specs/RepositoryStartup.cfg \
  -metadir "$metadir" \
  -cleanup \
  -workers 1 \
  specs/RepositoryStartup.tla
