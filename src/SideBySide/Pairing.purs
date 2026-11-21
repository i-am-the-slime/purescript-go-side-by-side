-- | Which PureScript lines and Go lines, or stretches of Go lines, belong together.
module SideBySide.Pairing
  ( Side(..)
  , module CodeMirror.View
  , Pairing
  , Partners
  , Span
  , pairing
  , partners
  , mappedLines
  , other
  , lineClasses
  , spanMarks
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import CodeMirror.View (Column(..), LineClass(..), LineNumber(..), Mark, MarkClass(..), Position)
import SideBySide.Example (GoSpan)

data Side = PureScript | Go

derive instance Eq Side

instance Show Side where
  show PureScript = "PureScript"
  show Go = "Go"

newtype Pairing = Pairing
  { goToPureScript :: Map LineNumber LineNumber
  , pureScriptToGo :: Map LineNumber (Array LineNumber)
  , spans :: Array { span :: Span, origin :: LineNumber }
  }

-- | The columns `from` up to `to` of a line.
type Span = { line :: LineNumber, from :: Column, to :: Column }

-- | The lines, and the stretches of lines, to light up together.
type Partners = { pureScript :: Array LineNumber, go :: Array LineNumber, spans :: Array Span }

-- | `origins` has one entry per Go line: the PureScript line it came from, if any. `goSpans` are
-- | the stretches of Go lines that come from another PureScript line than their line does.
pairing :: Array (Maybe Int) -> Array GoSpan -> Pairing
pairing origins goSpans = Pairing { goToPureScript, pureScriptToGo, spans: fromGoSpan <$> goSpans }
  where
  goToPureScript = foldlWithIndex addOrigin Map.empty origins
  pureScriptToGo = foldlWithIndex addGoLine Map.empty goToPureScript

  addOrigin index lines = case _ of
    Just origin -> Map.insert (LineNumber (index + 1)) (LineNumber origin) lines
    Nothing -> lines

  addGoLine goLine lines pureScriptLine =
    Map.insertWith (<>) pureScriptLine [ goLine ] lines

  fromGoSpan { line, from, to, origin } =
    { span: { line: LineNumber line, from: Column from, to: Column to }, origin: LineNumber origin }

-- | Everything that belongs with a position on one side, or nothing when it has no partner. On
-- | the Go side a stretch from another PureScript line wins over the line it is in.
partners :: Pairing -> Side -> Position -> Maybe Partners
partners (Pairing p) side { line, column } = case side of
  Go -> (spanOrigin <|> Map.lookup line p.goToPureScript) >>= fromPureScript
  PureScript -> fromPureScript line
  where
  spanOrigin = _.origin <$> Array.find (covers <<< _.span) p.spans

  covers span = span.line == line && span.from <= column && column < span.to

  fromPureScript pureScriptLine = do
    let goLines = fromMaybe [] (Map.lookup pureScriptLine p.pureScriptToGo)
    let spans = _.span <$> Array.filter (\found -> found.origin == pureScriptLine) p.spans
    if Array.null goLines && Array.null spans then Nothing
    else Just { pureScript: [ pureScriptLine ], go: goLines, spans }

-- | The lines on one side that have a partner on the other: a PureScript line whose code only
-- | shows up inside other lines' Go counts too.
mappedLines :: Pairing -> Side -> Array LineNumber
mappedLines (Pairing p) = case _ of
  Go -> Array.fromFoldable (Set.fromFoldable (Map.keys p.goToPureScript) <> Set.fromFoldable (_.span.line <$> p.spans))
  PureScript -> Array.fromFoldable (Set.fromFoldable (Map.values p.goToPureScript) <> Set.fromFoldable (_.origin <$> p.spans))

other :: Side -> Side
other PureScript = Go
other Go = PureScript

-- | Every line with a partner is "mapped"; the ones lit right now are also "lit".
lineClasses :: Array LineNumber -> Array LineNumber -> Array { line :: LineNumber, className :: LineClass }
lineClasses mapped lit = mapped <#> \line -> { line, className: classFor line }
  where
  classFor line = LineClass (if Array.elem line lit then "mapped lit" else "mapped")

-- | The lit stretches, marked "lit".
spanMarks :: Array Span -> Array Mark
spanMarks spans = spans <#> \{ line, from, to } -> { line, from, to, className: MarkClass "lit" }
