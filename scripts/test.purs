#!/usr/bin/env gogogo
-- | Runs the page's specs with bun.
-- |
-- |   gogogo scripts/test.purs
module RunTests where

import Script.Prelude

import Script.Files (changeDirectory, scriptDirectory)

main :: Effect Unit
main = run do
  here <- scriptDirectory
  changeDirectory (here / "..")
  xPipe "googoo" [ "build", "--js", "--quiet" ]
  xPipe "bun" [ "-e", "import(\"./output/Test.Main/index.js\").then(m => m.main())" ]
