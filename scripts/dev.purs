#!/usr/bin/env gogogo
-- | Serves the side-by-side page with Vite: extracts the examples once, compiles the PureScript, then
-- | `bunx vite`. Rebuild PureScript with `iris build` while it runs; Vite reloads the page.
-- |
-- |   gogogo scripts/dev.purs [docs-examples project]
-- |
-- | The examples are compiled with tools/iris unless `EXAMPLES_IRIS` names another; build.purs says
-- | where tools/iris comes from.
module Dev where

import Script.Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested ((/\))
import Script.Environment (setEnvUnlessSet)
import Script.Files (changeDirectory, scriptDirectory)
import Script.Text (substitute)

main :: Effect Unit
main = run do
  here <- scriptDirectory
  changeDirectory (here / "..")
  given <- args # liftEffect
  examples <- realpath (fromMaybe (scratchpad / "docs-examples") (Array.head given))
  useTheExamplesToolchain
  mkdirp "dist"
  extracted <- alreadyExtracted
  unless extracted (extractAndCombine examples)
  xPipe "bun" [ "install", "--silent" ]
  template <- readTextFile "page/template.html"
  write "index.html" ("<!doctype html>\n" <> forVite template)
  xPipe "googoo" [ "build", "--js", "--quiet" ]
  xPipe "bunx" [ "vite", "--open" ]
  where
  alreadyExtracted = do
    there <- fileExists "dist/data.json"
    if there then (_ /= "") <$> readTextFile "dist/data.json" else pure false

-- | The page template with the data fetched by page/dev.js instead of written into the page.
forVite :: String -> String
forVite = substitute
  [ """<script id="data" type="application/json"><!-- data --></script>""" /\ """<script id="data" type="application/json"></script>"""
  , """<script><!-- script --></script>""" /\ """<script type="module" src="/page/dev.js"></script>"""
  ]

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

-- | dist/data.json: the docs examples and the benchmarks, with the hand-written Go.
extractAndCombine :: forall r. FilePath -> Om r () Unit
extractAndCombine examples = do
  benchmarks <- (_ / "benchmarks") <$> (cwd # liftEffect)
  xPipe "gogogo" [ "scripts/extract.purs", examples, "dist/docs.json" ]
  xPipe "gogogo" [ "scripts/extract.purs", benchmarks, "dist/benchmarks.json" ]
  xPipe "gogogo" [ "scripts/combine.purs", "dist/data.json", "benchmarks/hand", "benchmarks/hand-idiomatic", "dist/docs.json", "dist/benchmarks.json" ]
