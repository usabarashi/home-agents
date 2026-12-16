#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

metadir="$(mktemp -d "${TMPDIR:-/tmp}/home-agents-container-tlc.XXXXXXXX")"
trap 'rm -rf "$metadir"' EXIT

tlc \
  -config specs/ContainerHelper.cfg \
  -metadir "$metadir" \
  -cleanup \
  -workers 1 \
  specs/ContainerHelper.tla
