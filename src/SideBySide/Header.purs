-- | The module header and imports of a PureScript file, or the package clause and imports of a Go
-- | file: the lines the panes show folded away.
module SideBySide.Header (Fold, headerFolds) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..))
import Data.String as String
import SideBySide.Pairing (LineNumber(..))

type Fold = { from :: LineNumber, to :: LineNumber }

-- | Every header that spans more than one line. Text can hold several Go files one after another.
headerFolds :: String -> Array Fold
headerFolds text = Array.mapMaybe foldAt (Array.filter (opensHeader <<< _.line) numbered)
  where
  lines = String.split (Pattern "\n") text
  numbered = Array.mapWithIndex (\index line -> { number: index + 1, line }) lines

  foldAt { number } = do
    let rest = Array.drop number numbered
    let body = Array.takeWhile (continuesHeader <<< _.line) rest
    last <- Array.last (Array.filter (not isBlank <<< _.line) body)
    pure { from: LineNumber number, to: LineNumber last.number }

  opensHeader line = startsWith "module " line || startsWith "package " line
  continuesHeader line = isBlank line || startsWith "import" line || startsWith " " line || startsWith "\t" line || startsWith ")" line
  isBlank line = String.trim line == ""
  startsWith prefix line = isJust (String.stripPrefix (Pattern prefix) line)
