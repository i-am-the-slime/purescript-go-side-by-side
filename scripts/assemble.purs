#!/usr/bin/env gogogo
-- | Puts the examples and the bundled page script into the page template: one HTML file that
-- | needs nothing else.
-- |
-- |   gogogo scripts/assemble.purs <template.html> <bundle.js> <data.json> <page.html>
module Assemble where

import Script.Prelude

import Data.String (Pattern(..), Replacement(..))
import Data.String as String

main :: Effect Unit
main = run do
  given <- args # liftEffect
  case given of
    [ template, bundle, examples, page ] -> do
      html <- readTextFile template
      script <- readTextFile bundle
      json <- readTextFile examples
      write page (fill { script, json } html)
      log ("wrote " <> page)
    _ -> do
      logError "usage: assemble.purs <template.html> <bundle.js> <data.json> <page.html>"
      exit 2 # liftEffect

-- | Neither the data nor the script may end the `<script>` element they sit in.
fill :: { script :: String, json :: String } -> String -> String
fill { script, json } =
  String.replace (Pattern "<!-- data -->") (Replacement (safeJson json))
    >>> String.replace (Pattern "<!-- script -->") (Replacement (safeScript script))
  where
  safeJson = String.replaceAll (Pattern "<") (Replacement "\\u003c")
  safeScript = String.replaceAll (Pattern "</script") (Replacement "<\\/script")
