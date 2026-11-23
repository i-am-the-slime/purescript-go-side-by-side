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
# The examples want an Iris that can put a //line directive before every Go statement. tools/iris
# is a copy of a release build (`cargo build --release -p iris-cli --locked` in an Iris workspace),
# kept out of version control; the benchmark numbers in src/SideBySide/Benchmarks.purs were taken
# with it.
if [ -z "${EXAMPLES_IRIS:-}" ] && [ -x tools/iris ]; then export EXAMPLES_IRIS=$PWD/tools/iris; fi
export IRIS_GO=${IRIS_GO:-$HOME/Developer/iris-go}
export GOTOOLCHAIN=${GOTOOLCHAIN:-go1.27.4} GOEXPERIMENT=${GOEXPERIMENT:-simd}

mkdir -p dist
gogogo scripts/extract.purs "$examples" dist/docs.json
gogogo scripts/extract.purs "$PWD/benchmarks" dist/benchmarks.json
bun scripts/combine.ts dist/data.json benchmarks/hand dist/docs.json dist/benchmarks.json
bun install --silent
iris build --quiet
bun build page/entry.js --format=iife --minify --define process.env.NODE_ENV='"production"' --outfile dist/page.js
gogogo scripts/assemble.purs page/template.html dist/page.js dist/data.json "$page"
