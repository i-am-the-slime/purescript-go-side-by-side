-- | The page: a rail of chapters, a picker for phones, and the two panes for the chosen example,
-- | or the page of library benchmarks.
module SideBySide.App (app) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Exception (try)
import Foreign (unsafeToForeign)
import React.Basic (keyed)
import React.Basic.Hooks (JSX, useEffect, useState')
import React.Basic.Hooks as React
import SideBySide.BenchmarkView (benchmarkPanel, librariesView, showcasePanel)
import SideBySide.Benchmarks (showcaseFor, timingFor)
import SideBySide.CodePane (codePane)
import SideBySide.Example (Chapter, Entry)
import SideBySide.Files (Shown, fileHolding, goFiles, pureScriptFile)
import SideBySide.Highlight (useHighlight)
import SideBySide.Pairing (Side(..), pairing)
import Web.HTML (window)
import Web.HTML.History (DocumentTitle(..), URL(..), replaceState)
import Web.HTML.Window as Window
import Yoga.React (component)
import Yoga.React.DOM.HTML as H

-- | The name in the address bar that shows the library benchmarks.
librariesPage :: String
librariesPage = "Libraries"

-- | `requested` is the page the address asked for, if any.
app :: { chapters :: Array Chapter, requested :: String } -> JSX
app = component "App" \{ chapters, requested } -> React.do
  let entries = chapters >>= _.entries
  shown /\ setShown <- useState' (startingPage entries requested)
  useEffect shown do
    rememberInAddressBar shown
    pure (pure unit)
  pure $ H.div { className: "page" }
    [ rail { chapters, shown, choose: setShown }
    , H.main {} (content entries shown)
    ]
  where
  content entries shown
    | shown == librariesPage = [ H.div { className: "intro" } [ H.div { className: "head" } [ H.h2 {} "Libraries against Go's own" ] ], librariesView ]
    | otherwise = case Array.find (named shown) entries of
        Nothing -> [ H.div { className: "head" } [ H.h2 {} "No examples" ] ]
        Just entry -> [ heading entry, keyed entry.example.name (panes { entry }) ]

  rememberInAddressBar name = void $ try do
    history <- window >>= Window.history
    replaceState (unsafeToForeign unit) (DocumentTitle "") (URL ("#" <> name)) history

-- | The page the address names if there is one, else the first example.
startingPage :: Array Entry -> String -> String
startingPage entries requested
  | requested == librariesPage || isJust (Array.find (named requested) entries) = requested
  | otherwise = fromMaybe "" (_.example.name <$> Array.head entries)

named :: String -> Entry -> Boolean
named name entry = entry.example.name == name

-- | The chapter list, and the same pages in a select that takes its place on phones.
rail :: { chapters :: Array Chapter, shown :: String, choose :: String -> Effect Unit } -> JSX
rail = component "Rail" \{ chapters, shown, choose } -> React.do
  pure $ H.nav { "aria-label": "Examples" }
    [ H.h1 {} "PureScript and Go, line by line"
    , H.p { className: "lede" } "What googoo writes for each example. Hover a line number on either side to see where it comes from, or a name for its type."
    , H.select { id: "picker", value: shown, onChange: choose } ((chapters <#> optionGroup) <> [ librariesOption ])
    , H.div { className: "list" } ((chapters >>= chapterButtons shown choose) <> librariesButtons shown choose)
    ]
  where
  optionGroup chapter = H.optgroup { label: chapter.title } (chapter.entries <#> \entry -> H.option { value: entry.example.name } entry.label)

  librariesOption = H.optgroup { label: librariesHeading } [ H.option { value: librariesPage } librariesLabel ]

  chapterButtons shown choose chapter = [ H.h2 {} chapter.title ] <> (chapter.entries <#> \entry -> button shown choose entry.example.name entry.label)

  librariesButtons shown choose = [ H.h2 {} librariesHeading, button shown choose librariesPage librariesLabel ]

  button shown choose name label = H.button
    { type: "button"
    , "aria-current": show (shown == name)
    , onClick: choose name
    }
    label

  librariesHeading = "Libraries against Go's own"
  librariesLabel = "HTTP and protobuf"

-- | The example's title, and how fast it runs if it is a benchmark or a real program.
heading :: Entry -> JSX
heading entry = H.div { className: "intro" }
  ( [ H.div { className: "head" }
        [ H.h2 {} entry.label
        , H.div { className: "legend" }
            [ H.span {} "Lines that belong together"
            , H.span { className: "hint" } "Click a line number to keep it lit"
            ]
        ]
    ]
      <> (Array.fromFoldable (timingFor entry.example.name) <#> benchmarkPanel entry.example)
      <> (Array.fromFoldable (showcaseFor entry.example.name) <#> showcasePanel entry.example)
  )

-- | Both panes for one example, the Go pane one file at a time: the files googoo wrote, then any
-- | Go written by hand for the example. The page keys them by the example, so each example starts
-- | with fresh editors and nothing lit. Lighting Go lines in another file switches the Go pane to
-- | that file, unless it shows the Go written by hand.
panes :: { entry :: Entry } -> JSX
panes = component "Panes" \{ entry } -> React.do
  let pairs = pairing entry.example.map entry.example.spans
  let files = goFiles entry.example
  let hand = entry.example.hand <#> \{ file, text } -> { file, text, offset: 0 }
  highlight <- useHighlight pairs
  shownGo /\ setShownGo <- useState' 0
  useEffect highlight.lit do
    for_ (highlight.lit >>= fileToShow files shownGo) setShownGo
    pure (pure unit)
  let
    pane side shown header = codePane
      { side
      , example: entry.example
      , shown
      , heading: header
      , pairing: pairs
      , lit: highlight.lit
      , onHoverLine: highlight.hoverLine
      , onClickLine: highlight.clickLine
      , onHoverCode: highlight.hoverCode
      }
    handPane shown header = codePane
      { side: Go
      , example: entry.example
      , shown
      , heading: header
      , pairing: pairing [] []
      , lit: Nothing
      , onHoverLine: \_ _ -> pure unit
      , onClickLine: \_ _ -> pure unit
      , onHoverCode: \_ _ -> pure unit
      }
  let pureScript = pureScriptFile entry.example
  let goTabs = tabs files hand shownGo setShownGo
  pure $ H.div { className: "panes" }
    [ pane PureScript pureScript (H.span { className: "file" } pureScript.file)
    , case Array.index files shownGo, Array.index hand (shownGo - Array.length files) of
        Just go, _ -> keyed (entry.example.name <> "/" <> go.file) (pane Go go goTabs)
        Nothing, Just written -> keyed (entry.example.name <> "/hand/" <> written.file) (handPane written goTabs)
        Nothing, Nothing -> pane Go pureScript goTabs
    ]
  where
  tabs :: Array Shown -> Array Shown -> Int -> (Int -> Effect Unit) -> JSX
  tabs files hand shownGo setShownGo = H.span { className: "tabs", role: "tablist" }
    ( Array.mapWithIndex (tab shownGo setShownGo "file") files
        <> handLabel hand
        <> Array.mapWithIndex (\index -> tab shownGo setShownGo "file hand" (index + Array.length files)) hand
    )

  handLabel hand = if Array.null hand then [] else [ H.span { className: "by-hand" } "by hand:" ]

  tab shownGo setShownGo className index shown = H.button
    { type: "button"
    , role: "tab"
    , className
    , "aria-selected": index == shownGo
    , onClick: setShownGo index
    }
    shown.file

  -- | The file to switch to when Go lines are lit for the other pane's sake: the shown file while
  -- | it holds one of them, else the file of the first. The Go written by hand stays put.
  fileToShow files shownGo lit = do
    let holders = fileHolding files <$> Array.sort (lit.partners.go <> (_.line <$> lit.partners.spans))
    if lit.scrollTo /= Just Go || shownGo >= Array.length files || Array.elem (Just shownGo) holders then Nothing
    else join (Array.head holders)
