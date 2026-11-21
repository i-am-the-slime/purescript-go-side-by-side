-- | Which PureScript lines and Go lines belong together.
module SideBySide.Pairing
  ( Side(..)
  , LineNumber(..)
  , Pairing
  , Partners
  , pairing
  , partners
  , mappedLines
  , other
  , lineClasses
  ) where

import Prelude

import Data.Array as Array
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Data.Set as Set
import Web.HTML.Common (ClassName(..))

data Side = PureScript | Go

derive instance Eq Side

instance Show Side where
  show PureScript = "PureScript"
  show Go = "Go"

-- | A line in an editor, counted from 1.
newtype LineNumber = LineNumber Int

derive instance Newtype LineNumber _
derive newtype instance Eq LineNumber
derive newtype instance Ord LineNumber
derive newtype instance Show LineNumber

newtype Pairing = Pairing
  { goToPureScript :: Map LineNumber LineNumber
  , pureScriptToGo :: Map LineNumber (Array LineNumber)
  }

-- | The lines to light up together.
type Partners = { pureScript :: Array LineNumber, go :: Array LineNumber }

-- | `origins` has one entry per Go line: the PureScript line it came from, if any.
pairing :: Array (Maybe Int) -> Pairing
pairing origins = Pairing { goToPureScript, pureScriptToGo }
  where
  goToPureScript = foldlWithIndex addOrigin Map.empty origins
  pureScriptToGo = foldlWithIndex addGoLine Map.empty goToPureScript

  addOrigin index lines = case _ of
    Just origin -> Map.insert (LineNumber (index + 1)) (LineNumber origin) lines
    Nothing -> lines

  addGoLine goLine lines pureScriptLine =
    Map.insertWith (<>) pureScriptLine [ goLine ] lines

-- | Everything that belongs with a line on one side, or nothing when the line has no partner.
partners :: Pairing -> Side -> LineNumber -> Maybe Partners
partners (Pairing p) side line = case side of
  Go -> Map.lookup line p.goToPureScript >>= fromPureScript
  PureScript -> fromPureScript line
  where
  fromPureScript pureScriptLine = do
    goLines <- Map.lookup pureScriptLine p.pureScriptToGo
    pure { pureScript: [ pureScriptLine ], go: goLines }

-- | The lines on one side that have a partner on the other.
mappedLines :: Pairing -> Side -> Array LineNumber
mappedLines (Pairing p) = case _ of
  Go -> Array.fromFoldable (Map.keys p.goToPureScript)
  PureScript -> Array.fromFoldable (Set.fromFoldable (Map.values p.goToPureScript))

other :: Side -> Side
other PureScript = Go
other Go = PureScript

-- | Every line with a partner is "mapped"; the ones lit right now are also "lit".
lineClasses :: Array LineNumber -> Array LineNumber -> Array { line :: LineNumber, className :: ClassName }
lineClasses mapped lit = mapped <#> \line -> { line, className: classFor line }
  where
  classFor line = ClassName (if Array.elem line lit then "mapped lit" else "mapped")
