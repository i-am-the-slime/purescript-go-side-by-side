-- | What is lit: the partners of the line number under the mouse or clicked last, or of the
-- | inlined stretch of Go under the mouse.
module SideBySide.Highlight
  ( Lit
  , Highlight
  , HighlightState
  , UseHighlight
  , useHighlight
  , initialHighlight
  , hoverLine
  , clickLine
  , hoverCode
  ) where

import Prelude

import CodeMirror.View (LineNumber, Position)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import React.Basic.Hooks (Hook, UseState, coerceHook, useState)
import React.Basic.Hooks as React
import SideBySide.Pairing (Pairing, Partners, Side(..), linePartners, mappedLines, other, spanPartners)

-- | The lines to light up, and the pane to scroll so they're in view, if any.
type Lit = { partners :: Partners, scrollTo :: Maybe Side }

type HighlightState = { pinned :: Maybe (Side /\ LineNumber), lit :: Maybe Lit }

type Highlight =
  { lit :: Maybe Lit
  , hoverLine :: Side -> LineNumber -> Effect Unit
  , clickLine :: Side -> LineNumber -> Effect Unit
  , hoverCode :: Side -> Position -> Effect Unit
  }

newtype UseHighlight hooks = UseHighlight (UseState HighlightState hooks)

derive instance Newtype (UseHighlight hooks) _

-- | Hovering line numbers follows the mouse until a click pins a line; clicking the pinned line
-- | number again lets go. Hovering code only lights inlined stretches of Go.
useHighlight :: Pairing -> Hook UseHighlight Highlight
useHighlight pairs = coerceHook React.do
  state /\ setState <- useState (initialHighlight pairs)
  pure
    { lit: state.lit
    , hoverLine: \side line -> setState (hoverLine pairs side line)
    , clickLine: \side line -> setState (clickLine pairs side line)
    , hoverCode: \side position -> setState (hoverCode pairs side position)
    }

-- | The first Go line with a partner starts out lit, without scrolling anything.
initialHighlight :: Pairing -> HighlightState
initialHighlight pairs = { pinned: Nothing, lit: firstLit }
  where
  firstLit = Array.findMap litAtStart (mappedLines pairs Go)

  litAtStart line = linePartners pairs Go line <#> { partners: _, scrollTo: Nothing }

-- | Leaves the state as it is when nothing changes, so React doesn't render again.
hoverLine :: Pairing -> Side -> LineNumber -> HighlightState -> HighlightState
hoverLine pairs side line = relight (litFrom side (linePartners pairs side line))

clickLine :: Pairing -> Side -> LineNumber -> HighlightState -> HighlightState
clickLine pairs side line state =
  if state.pinned == Just (side /\ line) then state { pinned = Nothing }
  else { pinned: Just (side /\ line), lit: litFrom side (linePartners pairs side line) }

-- | Over code, only an inlined stretch of Go lights anything; elsewhere what is lit stays lit.
hoverCode :: Pairing -> Side -> Position -> HighlightState -> HighlightState
hoverCode pairs side position state = case side, spanPartners pairs position of
  Go, Just found -> relight (litFrom side (Just found)) state
  _, _ -> state

relight :: Maybe Lit -> HighlightState -> HighlightState
relight lit state = if isJust state.pinned || lit == state.lit then state else state { lit = lit }

litFrom :: Side -> Maybe Partners -> Maybe Lit
litFrom side found = found <#> { partners: _, scrollTo: Just (other side) }
