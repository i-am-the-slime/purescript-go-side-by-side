-- | Which lines are lit: the partners of the line under the mouse, or of the line clicked last.
module SideBySide.Highlight
  ( Lit
  , Highlight
  , HighlightState
  , UseHighlight
  , useHighlight
  , initialHighlight
  , hoverLine
  , clickLine
  ) where

import Prelude

import CodeMirror.View (Column(..), LineNumber, Position)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import React.Basic.Hooks (Hook, UseState, coerceHook, useState)
import React.Basic.Hooks as React
import SideBySide.Pairing (Pairing, Partners, Side(..), mappedLines, other, partners)

-- | The lines to light up, and the pane to scroll so they're in view, if any.
type Lit = { partners :: Partners, scrollTo :: Maybe Side }

type HighlightState = { pinned :: Maybe (Side /\ LineNumber), lit :: Maybe Lit }

type Highlight =
  { lit :: Maybe Lit
  , hover :: Side -> Position -> Effect Unit
  , click :: Side -> Position -> Effect Unit
  }

newtype UseHighlight hooks = UseHighlight (UseState HighlightState hooks)

derive instance Newtype (UseHighlight hooks) _

-- | Hovering follows the mouse until a click pins a line; clicking the pinned line again lets go.
useHighlight :: Pairing -> Hook UseHighlight Highlight
useHighlight pairs = coerceHook React.do
  state /\ setState <- useState (initialHighlight pairs)
  pure
    { lit: state.lit
    , hover: \side position -> setState (hoverLine pairs side position)
    , click: \side position -> setState (clickLine pairs side position)
    }

-- | The first Go line with a partner starts out lit, without scrolling anything.
initialHighlight :: Pairing -> HighlightState
initialHighlight pairs = { pinned: Nothing, lit: firstLit }
  where
  firstLit = Array.findMap litAtStart (mappedLines pairs Go)

  litAtStart line = partners pairs Go { line, column: Column 0 } <#> { partners: _, scrollTo: Nothing }

-- | Leaves the state as it is when nothing changes, so React doesn't render again.
hoverLine :: Pairing -> Side -> Position -> HighlightState -> HighlightState
hoverLine pairs side position state =
  if isJust state.pinned || lit == state.lit then state else state { lit = lit }
  where
  lit = litFrom pairs side position

-- | Clicking anywhere on the pinned line lets go.
clickLine :: Pairing -> Side -> Position -> HighlightState -> HighlightState
clickLine pairs side position state =
  if state.pinned == Just (side /\ position.line) then state { pinned = Nothing }
  else { pinned: Just (side /\ position.line), lit: litFrom pairs side position }

litFrom :: Pairing -> Side -> Position -> Maybe Lit
litFrom pairs side position = partners pairs side position <#> \found -> { partners: found, scrollTo: Just (other side) }
