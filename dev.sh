#!/usr/bin/env bash
# Serves the side-by-side page with Vite: extracts the examples once, compiles the PureScript, then
# `bunx vite`. Rebuild PureScript with `iris build` while it runs; Vite reloads the page.
#
#   ./dev.sh [docs-examples project]
set -euo pipefail
cd "$(dirname "$0")"

scratchpad=/private/tmp/claude-501/-Users-mark-Developer/6b879e15-cbd5-43a2-bd86-225dca16f6f0/scratchpad
examples=$(cd "${1:-$scratchpad/docs-examples}" && pwd -P)
export IRIS=${IRIS:-iris}
# The Iris the examples are compiled with; build.sh says where tools/iris comes from.
if [ -z "${EXAMPLES_IRIS:-}" ] && [ -x tools/iris ]; then export EXAMPLES_IRIS=$PWD/tools/iris; fi
export IRIS_GO=${IRIS_GO:-$HOME/Developer/iris-go}
export GOTOOLCHAIN=${GOTOOLCHAIN:-go1.27.4} GOEXPERIMENT=${GOEXPERIMENT:-simd}

mkdir -p dist
if [ ! -s dist/data.json ]; then
  gogogo scripts/extract.purs "$examples" dist/docs.json
  gogogo scripts/extract.purs "$PWD/benchmarks" dist/benchmarks.json
  bun scripts/combine.ts dist/data.json benchmarks/hand dist/docs.json dist/benchmarks.json
fi
bun install --silent
sed -e "s|<script id=\"data\" type=\"application/json\"><!-- data --></script>|<script id=\"data\" type=\"application/json\"></script>|" -e "s|<script><!-- script --></script>|<script type=\"module\" src=\"/page/dev.js\"></script>|" page/template.html | { echo "<!doctype html>"; cat; } > index.html
iris build --quiet
exec bunx vite --open
