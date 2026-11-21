-- | Read-only CodeMirror panes whose lines can be marked with classes.
module SideBySide.Editor
  ( LineMark
  , readOnlyView
  , haskell
  , go
  , markLines
  , lineAt
  , lineTop
  , scrollTop
  , setScrollTop
  , viewportHeight
  , replaceDocument
  ) where

import Prelude

import CodeMirror (EditorView, Extension, createState, createView, defineHighlightStyle, syntaxHighlighting, tag, theme)
import Effect (Effect)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toNullable)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, mkEffectFn2, runEffectFn1, runEffectFn2, runEffectFn3)
import Foreign.Object as Object
import SideBySide.Header (Fold)
import SideBySide.Hover (Column, Tip)
import SideBySide.Pairing (LineNumber)
import SideBySide.Scroll (Pixels)
import Web.DOM.Element (Element)
import Web.HTML.Common (ClassName)

type LineMark = { line :: LineNumber, className :: ClassName }

-- | A pane showing code in a language, which nobody can type into, with a tip for the name under the mouse.
readOnlyView :: { parent :: Element, language :: Extension, tipAt :: LineNumber -> Column -> Effect (Maybe Tip) } -> Effect EditorView
readOnlyView { parent, language, tipAt } = createView { parent, state: createState { doc: "", extensions } }
  where
  extensions = [ readOnly, numbered, foldableHeaders, language, syntaxHighlighting tokenColours, paneTheme, lineMarks, tooltips tipAt ]

  tokenColours = defineHighlightStyle
    [ { tag: tag "keyword", color: "var(--tok-kw)" }
    , { tag: tag "string", color: "var(--tok-str)" }
    , { tag: tag "number", color: "var(--tok-num)" }
    , { tag: tag "atom", color: "var(--tok-num)" }
    , { tag: tag "typeName", color: "var(--tok-type)" }
    , { tag: tag "comment", color: "var(--tok-com)" }
    , { tag: tag "meta", color: "var(--tok-com)" }
    ]

  paneTheme = theme $ Object.fromHomogeneous
    { "&": Object.fromHomogeneous { height: "100%", color: "var(--tok-def)", backgroundColor: "var(--panel)", fontSize: "12.5px" }
    , "&.cm-focused": Object.fromHomogeneous { outline: "none" }
    , ".cm-scroller": Object.fromHomogeneous { fontFamily: "var(--font-code)", lineHeight: "1.55" }
    , ".cm-content": Object.fromHomogeneous { padding: "6px 0", cursor: "default" }
    , ".cm-gutters": Object.fromHomogeneous { backgroundColor: "var(--panel)", color: "var(--tok-com)", borderRight: "1px solid var(--rule)" }
    , ".cm-lineNumbers .cm-gutterElement": Object.fromHomogeneous { padding: "0 8px 0 6px", minWidth: "22px", fontVariantNumeric: "tabular-nums" }
    , ".cm-line": Object.fromHomogeneous { padding: "0 10px" }
    , ".cm-line.mapped": Object.fromHomogeneous { cursor: "pointer" }
    , ".cm-line.lit": Object.fromHomogeneous { backgroundColor: "var(--pair)", boxShadow: "inset 3px 0 0 var(--pair-edge)" }
    , ".cm-foldPlaceholder": Object.fromHomogeneous { backgroundColor: "var(--hover)", border: "1px solid var(--rule)", color: "var(--muted)", padding: "0 6px", borderRadius: "4px", cursor: "pointer" }
    , ".cm-foldGutter .cm-gutterElement": Object.fromHomogeneous { color: "var(--muted)", cursor: "pointer", padding: "0 4px" }
    , ".cm-tooltip": Object.fromHomogeneous { backgroundColor: "var(--panel)", color: "var(--ink)", border: "1px solid var(--rule)", borderRadius: "6px", boxShadow: "0 6px 20px rgba(0,0,0,.18)" }
    , ".hover-info": Object.fromHomogeneous { maxWidth: "560px", maxHeight: "300px", overflow: "auto" }
    , ".hover-info pre": Object.fromHomogeneous { margin: "0", padding: "6px 10px", fontFamily: "var(--font-code)", fontSize: "12px", whiteSpace: "pre-wrap" }
    , ".hover-info .documentation": Object.fromHomogeneous { padding: "6px 10px", borderTop: "1px solid var(--rule)", fontFamily: "var(--font-ui)", fontSize: "12.5px", whiteSpace: "pre-wrap", color: "var(--muted)" }
    , ".hover-info .diagnostic": Object.fromHomogeneous { borderTop: "1px solid var(--rule)" }
    , ".hover-info .diagnostic.error": Object.fromHomogeneous { color: "var(--tok-num)" }
    , ".hover-info .diagnostic.warning": Object.fromHomogeneous { color: "var(--tok-num)" }
    }

foreign import haskell :: Extension
foreign import go :: Extension
foreign import readOnly :: Extension
foreign import lineMarks :: Extension
foreign import numbered :: Extension

-- | Folding, with a placeholder for a folded header that says what's in it.
foreign import foldableHeaders :: Extension

tooltips :: (LineNumber -> Column -> Effect (Maybe Tip)) -> Extension
tooltips tipAt = tooltipsImpl (mkEffectFn2 \line column -> toNullable <$> tipAt line column)

foreign import tooltipsImpl :: EffectFn2 LineNumber Column (Nullable Tip) -> Extension

-- | Replaces every mark in the pane.
markLines :: EditorView -> Array LineMark -> Effect Unit
markLines = runEffectFn2 markLinesImpl

foreign import markLinesImpl :: EffectFn2 EditorView (Array LineMark) Unit

-- | The line under a point on the screen.
lineAt :: EditorView -> { x :: Pixels, y :: Pixels } -> Effect LineNumber
lineAt view { x, y } = runEffectFn3 lineAtImpl view x y

foreign import lineAtImpl :: EffectFn3 EditorView Pixels Pixels LineNumber

-- | How far down the document a line starts.
lineTop :: EditorView -> LineNumber -> Effect Pixels
lineTop = runEffectFn2 lineTopImpl

foreign import lineTopImpl :: EffectFn2 EditorView LineNumber Pixels

scrollTop :: EditorView -> Effect Pixels
scrollTop = runEffectFn1 scrollTopImpl

foreign import scrollTopImpl :: EffectFn1 EditorView Pixels

setScrollTop :: EditorView -> Pixels -> Effect Unit
setScrollTop = runEffectFn2 setScrollTopImpl

foreign import setScrollTopImpl :: EffectFn2 EditorView Pixels Unit

viewportHeight :: EditorView -> Effect Pixels
viewportHeight = runEffectFn1 viewportHeightImpl

foreign import viewportHeightImpl :: EffectFn1 EditorView Pixels

-- | Shows other code, unmarked, scrolled to the top and with these line ranges folded.
replaceDocument :: EditorView -> { text :: String, folds :: Array Fold } -> Effect Unit
replaceDocument view { text, folds } = runEffectFn3 replaceDocumentImpl view text folds

foreign import replaceDocumentImpl :: EffectFn3 EditorView String (Array Fold) Unit
