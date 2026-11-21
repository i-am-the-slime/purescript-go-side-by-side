-- | A pane shows one file at a time; its lines are numbered among all of the side's lines.
module SideBySide.Files
  ( Shown
  , pureScriptFile
  , goFiles
  , fileHolding
  , toLocal
  , toGlobal
  ) where

import Prelude

import CodeMirror.View (LineNumber(..))
import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..))
import Data.String as String
import SideBySide.Example (Example)

-- | `offset` lines of the side come before the file's first line.
type Shown = { file :: String, text :: String, offset :: Int }

pureScriptFile :: Example -> Shown
pureScriptFile example = { file: "src/Ex/" <> example.name <> ".purs", text: example.purs, offset: 0 }

-- | The example's Go cut into its files. The extractor puts a blank line between two files.
goFiles :: Example -> Array Shown
goFiles example = Array.mapWithIndex cut example.files
  where
  cut index { file, start } = { file, offset: start, text: String.joinWith "\n" (Array.slice start (endOf index) lines) }

  endOf index = maybe (Array.length lines) (\next -> next.start - 1) (Array.index example.files (index + 1))

  lines = String.split (Pattern "\n") example.go

-- | Which of the files holds a line of the side.
fileHolding :: Array Shown -> LineNumber -> Maybe Int
fileHolding files (LineNumber line) = Array.findLastIndex (\shown -> shown.offset < line) files

-- | Where a line of the side is in the file, if the file has it.
toLocal :: Shown -> LineNumber -> Maybe LineNumber
toLocal shown (LineNumber line) =
  if local >= 1 && local <= lineCount then Just (LineNumber local) else Nothing
  where
  local = line - shown.offset
  lineCount = Array.length (String.split (Pattern "\n") shown.text)

toGlobal :: Shown -> LineNumber -> LineNumber
toGlobal shown (LineNumber line) = LineNumber (line + shown.offset)
