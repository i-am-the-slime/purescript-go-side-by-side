#!/usr/bin/env bash
# Builds the side-by-side page: compiles the examples to Go, asks Iris's language server about
# them, builds the page with Iris's JavaScript backend, bundles it with bun, and puts everything
# into one HTML file.
#
#   ./build.sh [docs-examples project] [page.html]
set -euo pipefail
cd "$(dirname "$0")"

scratchpad=/private/tmp/claude-501/-Users-mark-Developer/6b879e15-cbd5-43a2-bd86-225dca16f6f0/scratchpad
examples=$(cd "${1:-$scratchpad/docs-examples}" && pwd -P)
page=${2:-$scratchpad/sidebyside/purescript-and-go.html}

export IRIS=${IRIS:-iris}
# The examples want an Iris that can put a //line directive before every Go statement.
lines_iris=$HOME/Developer/iris-ws-linesall/target/release/iris
if [ -z "${EXAMPLES_IRIS:-}" ] && [ -x "$lines_iris" ]; then export EXAMPLES_IRIS=$lines_iris; fi
export IRIS_GO=${IRIS_GO:-$HOME/Developer/iris-go}

mkdir -p dist
gogogo scripts/extract.purs "$examples" dist/data.json
bun install --silent
iris build --quiet
bun build page/entry.js --format=iife --minify --define process.env.NODE_ENV='"production"' --outfile dist/page.js
gogogo scripts/assemble.purs page/template.html dist/page.js dist/data.json "$page"
