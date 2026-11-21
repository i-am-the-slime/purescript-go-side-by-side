#!/usr/bin/env bash
# Runs the page's specs with bun.
set -euo pipefail
cd "$(dirname "$0")"
iris build --quiet
bun -e 'import("./output/Test.Main/index.js").then(m => m.main())'
