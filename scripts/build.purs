#!/usr/bin/env gogogo
-- | Builds the side-by-side page: compiles the examples to Go, asks Iris's language server about
-- | them, builds the page with Iris's JavaScript backend, bundles it with bun, and puts everything
-- | into one HTML file.
-- |
-- |   gogogo scripts/build.purs [docs-examples project] [page.html]
-- |
-- | The examples want an Iris that can put a //line directive before every Go statement. tools/iris
-- | is a copy of a release build (`cargo build --release -p iris-cli --locked` in an Iris workspace),
-- | kept out of version control; the benchmark numbers in src/SideBySide/Benchmarks.purs were taken
-- | with it. `EXAMPLES_IRIS` picks another one.
module Build where

import Script.Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Script.Environment (setEnvUnlessSet)
import Script.Files (changeDirectory, scriptDirectory)

main :: Effect Unit
main = run do
  here <- scriptDirectory
  changeDirectory (here / "..")
  given <- args # liftEffect
  examples <- realpath (fromMaybe (scratchpad / "docs-examples") (Array.index given 0))
  let page = fromMaybe (scratchpad / "sidebyside" / "purescript-and-go.html") (Array.index given 1)
  useTheExamplesToolchain
  mkdirp "dist"
  extractAndCombine examples
  xPipe "bun" [ "install", "--silent" ]
  xPipe "googoo" [ "build", "--js", "--quiet" ]
  xPipe "bun" [ "build", "page/entry.js", "--format=iife", "--minify", "--define", "process.env.NODE_ENV=\"production\"", "--outfile", "dist/page.js" ]
  xPipe "gogogo" [ "scripts/assemble.purs", "page/template.html", "dist/page.js", "dist/data.json", page ]

scratchpad :: FilePath
scratchpad = "/private/tmp/claude-501/-Users-mark-Developer/6b879e15-cbd5-43a2-bd86-225dca16f6f0/scratchpad"

-- | The googoo and Go the examples are compiled with, unless the environment names others. googoo
-- | builds against the released iris-go runtime unless IRIS_GO names a local one.
useTheExamplesToolchain :: forall r. Om r () Unit
useTheExamplesToolchain = do
  _ <- setEnvUnlessSet "IRIS" "googoo"
  pinnedIris <- fileExists "tools/iris"
  absolutePinnedIris <- (_ / "tools" / "iris") <$> (cwd # liftEffect)
  when pinnedIris (void (setEnvUnlessSet "EXAMPLES_IRIS" absolutePinnedIris))
  _ <- setEnvUnlessSet "GOTOOLCHAIN" "go1.27.4"
  _ <- setEnvUnlessSet "GOEXPERIMENT" "simd"
  pure unit

-- | dist/data.json: the docs examples, the benchmarks and the real programs, with the
-- | hand-written Go.
extractAndCombine :: forall r. FilePath -> Om r () Unit
extractAndCombine examples = do
  here <- cwd # liftEffect
  xPipe "gogogo" [ "scripts/extract.purs", examples, "dist/docs.json" ]
  xPipe "gogogo" [ "scripts/extract.purs", here / "benchmarks", "dist/benchmarks.json" ]
  xPipe "gogogo" [ "scripts/extract.purs", here / "showcases", "dist/showcases.json" ]
  xPipe "gogogo" [ "scripts/combine.purs", "dist/data.json", "benchmarks/hand:showcases/hand", "benchmarks/hand-idiomatic", "dist/docs.json", "dist/benchmarks.json", "dist/showcases.json" ]
