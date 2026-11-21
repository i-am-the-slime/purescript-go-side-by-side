-- | The page: a rail of chapters, a picker for phones, and the two panes for the chosen example.
module SideBySide.App (app) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Exception (try)
import Foreign (unsafeToForeign)
import React.Basic (keyed)
import React.Basic.Hooks (JSX, useEffect, useState')
import React.Basic.Hooks as React
import SideBySide.CodePane (codePane)
import SideBySide.Example (Chapter, Entry)
import SideBySide.Files (fileHolding, goFiles, pureScriptFile)
import SideBySide.Highlight (useHighlight)
import SideBySide.Pairing (Side(..), pairing)
import Web.HTML (window)
import Web.HTML.History (DocumentTitle(..), URL(..), replaceState)
import Web.HTML.Window as Window
import Yoga.React (component)
import Yoga.React.DOM.HTML as H

-- | `requested` is the example the address asked for, if any.
app :: { chapters :: Array Chapter, requested :: String } -> JSX
app = component "App" \{ chapters, requested } -> React.do
  let entries = chapters >>= _.entries
  let first = Array.find (named requested) entries <|> Array.head entries
  shown /\ setShown <- useState' first
  useEffect (map _.example.name shown) do
    for_ shown rememberInAddressBar
    pure (pure unit)
  let choose name = for_ (Array.find (named name) entries) (setShown <<< Just)
  pure $ H.div { className: "page" }
    [ rail { chapters, shown: map _.example.name shown, choose }
    , H.main {} case shown of
        Nothing -> [ H.div { className: "head" } [ H.h2 {} "No examples" ] ]
        Just entry ->
          [ heading entry
          , keyed entry.example.name (panes { entry })
          ]
    ]
  where
  named name entry = entry.example.name == name

  rememberInAddressBar entry = void $ try do
    history <- window >>= Window.history
    replaceState (unsafeToForeign unit) (DocumentTitle "") (URL ("#" <> entry.example.name)) history

-- | The chapter list, and the same examples in a select that takes its place on phones.
rail :: { chapters :: Array Chapter, shown :: Maybe String, choose :: String -> Effect Unit } -> JSX
rail = component "Rail" \{ chapters, shown, choose } -> React.do
  pure $ H.nav { "aria-label": "Examples" }
    [ H.h1 {} "PureScript and Go, line by line"
    , H.p { className: "lede" } "What Iris writes for each example. Hover a line number on either side to see where it comes from, or a name for its type."
    , H.select { id: "picker", value: fromMaybe "" shown, onChange: choose } (chapters <#> optionGroup)
    , H.div { className: "list" } (chapters >>= chapterButtons shown choose)
    ]
  where
  optionGroup chapter = H.optgroup { label: chapter.title } (chapter.entries <#> \entry -> H.option { value: entry.example.name } entry.label)

  chapterButtons shown choose chapter = [ H.h2 {} chapter.title ] <> (chapter.entries <#> button shown choose)

  button shown choose entry = H.button
    { type: "button"
    , "aria-current": show (shown == Just entry.example.name)
    , onClick: choose entry.example.name
    }
    entry.label

heading :: Entry -> JSX
heading entry = H.div { className: "head" }
  [ H.h2 {} entry.label
  , H.div { className: "legend" }
      [ H.span {} "Lines that belong together"
      , H.span { className: "hint" } "Click a line number to keep it lit"
      ]
  ]

-- | Both panes for one example, the Go pane one file at a time. The page keys them by the
-- | example, so each example starts with fresh editors and nothing lit. Lighting Go lines in
-- | another file switches the Go pane to that file.
panes :: { entry :: Entry } -> JSX
panes = component "Panes" \{ entry } -> React.do
  let pairs = pairing entry.example.map entry.example.spans
  let files = goFiles entry.example
  highlight <- useHighlight pairs
  shownGo /\ setShownGo <- useState' 0
  useEffect highlight.lit do
    for_ (highlight.lit >>= fileToShow files shownGo) setShownGo
    pure (pure unit)
  let
    pane side shown heading = codePane
      { side
      , example: entry.example
      , shown
      , heading
      , pairing: pairs
      , lit: highlight.lit
      , onHoverLine: highlight.hoverLine
      , onClickLine: highlight.clickLine
      , onHoverCode: highlight.hoverCode
      }
  let pureScript = pureScriptFile entry.example
  let go = fromMaybe pureScript (Array.index files shownGo)
  pure $ H.div { className: "panes" }
    [ pane PureScript pureScript (H.span { className: "file" } pureScript.file)
    , keyed (entry.example.name <> "/" <> go.file) (pane Go go (tabs files shownGo setShownGo))
    ]
  where
  tabs files shownGo setShownGo = H.span { className: "tabs", role: "tablist" } (Array.mapWithIndex (tab shownGo setShownGo) files)

  tab shownGo setShownGo index shown = H.button
    { type: "button"
    , role: "tab"
    , className: "file"
    , "aria-selected": index == shownGo
    , onClick: setShownGo index
    }
    shown.file

  -- | The file to switch to when Go lines are lit for the other pane's sake: the shown file while
  -- | it holds one of them, else the file of the first.
  fileToShow files shownGo lit = do
    let holders = fileHolding files <$> Array.sort (lit.partners.go <> (_.line <$> lit.partners.spans))
    if lit.scrollTo /= Just Go || Array.elem (Just shownGo) holders then Nothing
    else join (Array.head holders)
