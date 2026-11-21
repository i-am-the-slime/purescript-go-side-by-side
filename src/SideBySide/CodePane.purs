-- | One read-only CodeMirror pane, PureScript or Go, whose lines light up with their partners.
module SideBySide.CodePane (codePane) where

import Prelude

import CodeMirror (EditorView, Extension, HighlightStyle, createState, createView, defineHighlightStyle, destroy, syntaxHighlighting, tag, theme)
import CodeMirror.LegacyModes as LegacyModes
import CodeMirror.View as View
import CodeMirror.View (Column(..), LineNumber(..), MouseEventName(..), Pixels(..), PlaceholderTitle(..), Position, TabSize(..), Tooltip, characterAtCoords, codeFolding, foldGutterWith, foldLines, foldable, noCursor, hoverTooltip, lineAtCoords, lineNumbersWith, lineTop, mouseHandler, onGutter, readOnly, scrollTop, setLineClasses, setMarkClasses, setScrollTop, tabSize, viewportHeight)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Nullable as Nullable
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Type.Row.Homogeneous (class Homogeneous)
import React.Basic.Hooks (JSX, readRef, useEffect, useLayoutEffect, useRef)
import React.Basic.Hooks as React
import SideBySide.Example (Example)
import SideBySide.Files (Shown, toGlobal, toLocal)
import SideBySide.Header (headerFolds)
import SideBySide.Highlight (Lit)
import SideBySide.Hover (Tip, tipAt)
import SideBySide.Pairing (Pairing, Side(..), lineClasses, mappedLines, spanMarks)
import SideBySide.Scroll (scrollFor)
import SideBySide.Tip (tipElement)
import Web.DOM (Node)
import Web.DOM.Element as Element
import Web.UIEvent.MouseEvent as MouseEvent
import Yoga.React (component)
import Yoga.React.DOM.Attributes (reactRef)
import Yoga.React.DOM (text)
import Yoga.React.DOM.HTML as H

type Props =
  { side :: Side
  , example :: Example
  , shown :: Shown
  , heading :: JSX
  , pairing :: Pairing
  , lit :: Maybe Lit
  , onHoverLine :: Side -> LineNumber -> Effect Unit
  , onClickLine :: Side -> LineNumber -> Effect Unit
  , onHoverCode :: Side -> Position -> Effect Unit
  }

-- | The pane makes its editor when it mounts; the panes are keyed by example, so a new example
-- | gets new editors.
codePane :: Props -> JSX
codePane = component "CodePane" \props -> React.do
  host <- useRef (null :: Nullable Node)
  editor <- useRef (Nothing :: Maybe EditorView)
  useLayoutEffect unit do
    parent <- readRef host
    case Nullable.toMaybe parent >>= Element.fromNode of
      Nothing -> pure (pure unit)
      Just element -> do
        view <- makeEditor props element
        React.writeRef editor (Just view)
        pure (destroy view)
  useEffect props.lit do
    view <- readRef editor
    for_ view (showLit props)
    pure (pure unit)
  pure $ H.section { className: paneClass props.side }
    [ H.header {} [ H.i { className: "dot" } ([] :: Array JSX), text (language props.side), text " ", props.heading ]
    , H.div { className: "host", id: hostId props.side, ref: reactRef host } ([] :: Array JSX)
    ]
  where
  hostId PureScript = "pshost"
  hostId Go = "gohost"

  paneClass PureScript = "pane ps"
  paneClass Go = "pane go"

  language PureScript = "PureScript"
  language Go = "Go"

-- | An editor for the pane's side of the example, with the header folded away.
makeEditor :: Props -> Element.Element -> Effect EditorView
makeEditor props parent = do
  self <- Ref.new Nothing
  view <- createView { parent, state: createState { doc: text, extensions: extensions self } }
  Ref.write (Just view) self
  foldLines view (headerFolds text)
  pure view
  where
  text = props.shown.text

  endOfHeader line = _.to <$> Array.find (\fold -> fold.from == line) (headerFolds text)

  extensions self =
    [ readOnly
    , noCursor
    , tabSize (TabSize 4)
    , lineNumbersWith
        [ onGutter (MouseEventName "mouseover") hoverLine
        , onGutter (MouseEventName "mousedown") clickLine
        ]
    , codeFolding { placeholder: (_ <> "  … imports"), title: PlaceholderTitle "Show the imports" }
    , foldGutterWith [ onGutter (MouseEventName "mouseover") hoverLine ]
    , foldable endOfHeader
    , languageOf props.side
    , syntaxHighlighting tokenColours
    , paneTheme
    , View.lineClasses
    , View.markClasses
    , hoverTooltip (tooltipAt props)
    , mouseHandler (MouseEventName "mousemove") (underMouse self { onCode: hoverCode, onBlank: hoverLine })
    , mouseHandler (MouseEventName "mousedown") (underMouse self { onCode: \_ -> pure unit, onBlank: clickLine })
    ]

  hoverLine line = props.onHoverLine props.side (toGlobal props.shown line)

  clickLine line = props.onClickLine props.side (toGlobal props.shown line)

  hoverCode position = props.onHoverCode props.side position { line = toGlobal props.shown position.line }

  underMouse self handlers event = do
    view <- Ref.read self
    for_ view \editorView -> do
      character <- characterAtCoords editorView (coordinates event)
      case character of
        Just position | not (blankAt position) -> handlers.onCode position
        _ -> lineAtCoords editorView (coordinates event) >>= handlers.onBlank

  coordinates event = { x: pixels (MouseEvent.clientX event), y: pixels (MouseEvent.clientY event) }

  blankAt { line, column } = maybe true isBlank (Array.index lines (un LineNumber line - 1) >>= CodeUnits.charAt (un Column column))

  lines = String.split (Pattern "\n") text

  isBlank character = character == ' ' || character == '\t'

  pixels = Pixels <<< toNumber

  languageOf PureScript = LegacyModes.haskell
  languageOf Go = LegacyModes.go

-- | What the language server said about the name under the mouse. Only PureScript has hover info.
tooltipAt :: Props -> LineNumber -> Column -> Effect (Maybe Tooltip)
tooltipAt props line column = for found \tip -> pure { from: tip.from, to: tip.to, create: tipElement tip }
  where
  found :: Maybe Tip
  found = case props.side of
    PureScript -> tipAt props.example line column
    Go -> Nothing

-- | Marks the lines that have partners, lights the lit lines and stretches, and scrolls them into
-- | view when asked.
showLit :: Props -> EditorView -> Effect Unit
showLit props view = do
  setLineClasses view (lineClasses (local (mappedLines props.pairing props.side)) litLines)
  setMarkClasses view (spanMarks litSpans)
  when (map _.scrollTo props.lit == Just (Just props.side)) do
    for_ (Array.head (Array.sort (litLines <> (_.line <$> litSpans)))) \target -> do
      viewport <- { lineTop: _, scrollTop: _, height: _ } <$> lineTop view target <*> scrollTop view <*> viewportHeight view
      for_ (scrollFor viewport) (setScrollTop view)
  where
  litLines = local (maybe [] (linesOn props.side <<< _.partners) props.lit)

  litSpans = case props.side of
    PureScript -> []
    Go -> Array.mapMaybe localSpan (maybe [] _.partners.spans props.lit)

  local = Array.mapMaybe (toLocal props.shown)

  localSpan span = toLocal props.shown span.line <#> span { line = _ }

  linesOn PureScript = _.pureScript
  linesOn Go = _.go

tokenColours :: HighlightStyle
tokenColours = defineHighlightStyle
  [ { tag: tag "keyword", color: "var(--tok-kw)" }
  , { tag: tag "string", color: "var(--tok-str)" }
  , { tag: tag "number", color: "var(--tok-num)" }
  , { tag: tag "atom", color: "var(--tok-num)" }
  , { tag: tag "typeName", color: "var(--tok-type)" }
  , { tag: tag "comment", color: "var(--tok-com)" }
  , { tag: tag "meta", color: "var(--tok-com)" }
  ]

paneTheme :: Extension
paneTheme = theme $ Object.fromHomogeneous
  { "&": style { height: "100%", color: "var(--tok-def)", backgroundColor: "var(--panel)", fontSize: "12.5px" }
  , "&.cm-focused": style { outline: "none" }
  , ".cm-scroller": style { fontFamily: "var(--font-code)", lineHeight: "1.55" }
  , ".cm-content": style { padding: "6px 0", cursor: "default" }
  , ".cm-gutters": style { backgroundColor: "var(--panel)", color: "var(--tok-com)", borderRight: "1px solid var(--rule)" }
  , ".cm-lineNumbers .cm-gutterElement": style { padding: "0 8px 0 6px", minWidth: "22px", fontVariantNumeric: "tabular-nums", cursor: "pointer" }
  , ".cm-lineNumbers .cm-gutterElement:hover": style { color: "var(--ink)" }
  , ".cm-foldGutter .cm-gutterElement": style { color: "var(--muted)", cursor: "pointer", padding: "0 4px" }
  , ".cm-line": style { padding: "0 10px" }
  , ".cm-line.lit": style { backgroundColor: "var(--pair)" }
  , ".cm-line span.lit": style { backgroundColor: "var(--pair)" }
  , ".cm-foldPlaceholder": style { backgroundColor: "var(--hover)", border: "1px solid var(--rule)", color: "var(--muted)", padding: "0 6px", cursor: "pointer" }
  , ".cm-tooltip": style { backgroundColor: "var(--panel)", color: "var(--ink)", border: "1px solid var(--rule)", boxShadow: "0 6px 20px rgba(0,0,0,.18)" }
  }
  where
  style :: forall r. Homogeneous r String => Record r -> Object.Object String
  style = Object.fromHomogeneous
