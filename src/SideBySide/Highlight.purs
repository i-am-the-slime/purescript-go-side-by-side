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

import CodeMirror.View (LineNumber)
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
  , hover :: Side -> LineNumber -> Effect Unit
  , click :: Side -> LineNumber -> Effect Unit
  }

newtype UseHighlight hooks = UseHighlight (UseState HighlightState hooks)

derive instance Newtype (UseHighlight hooks) _

-- | Hovering follows the mouse until a click pins a line; clicking the pinned line again lets go.
useHighlight :: Pairing -> Hook UseHighlight Highlight
useHighlight pairs = coerceHook React.do
  state /\ setState <- useState (initialHighlight pairs)
  pure
    { lit: state.lit
    , hover: \side line -> setState (hoverLine pairs side line)
    , click: \side line -> setState (clickLine pairs side line)
    }

-- | The first Go line with a partner starts out lit, without scrolling anything.
initialHighlight :: Pairing -> HighlightState
initialHighlight pairs = { pinned: Nothing, lit: firstLit }
  where
  firstLit = do
    line <- Array.head (mappedLines pairs Go)
    found <- partners pairs Go line
    pure { partners: found, scrollTo: Nothing }

-- | Leaves the state as it is when nothing changes, so React doesn't render again.
hoverLine :: Pairing -> Side -> LineNumber -> HighlightState -> HighlightState
hoverLine pairs side line state =
  if isJust state.pinned || lit == state.lit then state else state { lit = lit }
  where
  lit = litFrom pairs side line

clickLine :: Pairing -> Side -> LineNumber -> HighlightState -> HighlightState
clickLine pairs side line state =
  if state.pinned == Just (side /\ line) then state { pinned = Nothing }
  else { pinned: Just (side /\ line), lit: litFrom pairs side line }

litFrom :: Pairing -> Side -> LineNumber -> Maybe Lit
litFrom pairs side line = partners pairs side line <#> \found -> { partners: found, scrollTo: Just (other side) }
