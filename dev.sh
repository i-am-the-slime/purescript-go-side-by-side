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
lines_iris=$HOME/Developer/iris-ws-linesall/target/release/iris
if [ -z "${EXAMPLES_IRIS:-}" ] && [ -x "$lines_iris" ]; then export EXAMPLES_IRIS=$lines_iris; fi
export IRIS_GO=${IRIS_GO:-$HOME/Developer/iris-go}

mkdir -p dist
[ -s dist/data.json ] || gogogo scripts/extract.purs "$examples" dist/data.json
bun install --silent
sed -e "s|<script id=\"data\" type=\"application/json\"><!-- data --></script>|<script id=\"data\" type=\"application/json\"></script>|" -e "s|<script><!-- script --></script>|<script type=\"module\" src=\"/page/dev.js\"></script>|" page/template.html | { echo "<!doctype html>"; cat; } > index.html
iris build --quiet
exec bunx vite --open
