#!/usr/bin/env gogogo
-- | Puts the examples of several extractions into one data.json, each with the Go written by hand
-- | for it, if any: the .go files in <hand dir>/<example>/, main.go first, then those in
-- | <idiomatic hand dir>/<example>/ as idiomatic/<file>. Either may be several directories
-- | separated by colons, looked in in turn.
-- |
-- |   gogogo scripts/combine.purs <data.json> <hand dir> <idiomatic hand dir> <extracted.json>...
module Combine where

import Script.Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Foreign (Foreign)
import Foreign.Object (Object)
import Foreign.Object as Object
import Script.Files (readJSONFile)
import Script.Text (trimEnd)
import Yoga.JSON (read_, writeImpl)

main :: Effect Unit
main = run do
  given <- args # liftEffect
  case Array.uncons given of
    Just { head: output, tail } | [ handDirectory, idiomaticDirectory ] <- Array.take 2 tail, extracted <- Array.drop 2 tail, not (Array.null extracted) -> do
      examples <- Array.concat <$> for extracted (readJSONFile @(Array Example))
      combined <- for examples (withHandWrittenGo { handDirectory, idiomaticDirectory })
      write output (writeJSON combined)
      log (show (Array.length combined) <> " examples, " <> show (Array.length (Array.filter hasHandWrittenGo combined)) <> " with hand-written Go")
    _ -> do
      logError "usage: combine.purs <data.json> <hand dir> <idiomatic hand dir> <extracted.json>..."
      exit 2 # liftEffect

-- | An example as extract.purs wrote it, every field kept as it is.
type Example = Object Foreign

type HandWritten = { file :: String, text :: String }

-- | The Go that runs the example's algorithm, then any idiomatic Go, filed under idiomatic/.
withHandWrittenGo :: forall r. { handDirectory :: FilePath, idiomaticDirectory :: FilePath } -> Example -> Om r () Example
withHandWrittenGo { handDirectory, idiomaticDirectory } example = do
  sameAlgorithm <- firstHandWritten handDirectory
  idiomatic <- firstHandWritten idiomaticDirectory
  pure (Object.insert "hand" (writeImpl (sameAlgorithm <> (underIdiomatic <$> idiomatic))) example)
  where
  nameOf = fromMaybe "" <<< (read_ @String <=< Object.lookup "name")
  underIdiomatic written = written { file = "idiomatic/" <> written.file }
  firstHandWritten directories = fromMaybe [] <<< Array.find (not Array.null) <$> for (String.split (Pattern ":") directories) \directory -> handWritten (directory / nameOf example)

hasHandWrittenGo :: Example -> Boolean
hasHandWrittenGo example = case read_ =<< Object.lookup "hand" example of
  Just (files :: Array HandWritten) -> not (Array.null files)
  Nothing -> false

-- | The .go files of an example's hand-written directory, main.go first, without trailing blanks.
handWritten :: forall r. FilePath -> Om r () (Array HandWritten)
handWritten directory = do
  there <- isDir directory
  if not there then pure []
  else do
    names <- listDir directory
    for (Array.sortWith mainFirst (Array.filter isGo names)) \file -> do
      text <- readTextFile (directory / file)
      pure { file, text: trimEnd text }
  where
  isGo name = String.stripSuffix (Pattern ".go") name /= Nothing
  mainFirst name = (name /= "main.go") /\ name
