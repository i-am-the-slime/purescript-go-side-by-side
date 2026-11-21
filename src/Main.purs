-- | PureScript on the left, the Go Iris writes for it on the right; hovering a line lights up its partners.
module Main (main) where

import Prelude

import CodeMirror (EditorView)
import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (for)
import Control.Alt ((<|>))
import Data.String as String
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Exception (throw, try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (unsafeToForeign)
import SideBySide.Dom (appendTo, byId, create, on, readText, setAttribute, setText)
import SideBySide.Editor (lineAt, lineTop, markLines, readOnlyView, replaceDocument, scrollTop, setScrollTop, viewportHeight)
import SideBySide.Editor as Editor
import SideBySide.Example (Chapter, Entry, Example, table)
import SideBySide.Header (headerFolds)
import SideBySide.Hover (tipAt)
import SideBySide.Pairing (LineNumber(..), Pairing, Partners, Side(..), lineClasses, mappedLines, pairing, partners, other)
import SideBySide.Scroll (Pixels(..), scrollFor)
import Web.DOM.Element (Element)
import Web.Event.Event (Event)
import Web.HTML (window)
import Web.HTML.History (DocumentTitle(..), URL(..), replaceState)
import Web.HTML.HTMLSelectElement as Select
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.UIEvent.MouseEvent as MouseEvent
import Yoga.JSON (readJSON_)

main :: Effect Unit
main = do
  examples <- embeddedExamples
  app <- makeApp (table examples)
  listChapters app
  traverse_ (wireHover app) [ PureScript, Go ]
  requested <- window >>= Window.location >>= Location.hash
  for_ (findEntry app (String.drop 1 requested) <|> Array.head (entries app)) (showEntry app)

type App =
  { chapters :: Array Chapter
  , editors :: Side -> EditorView
  , buttons :: Ref (Array (String /\ Element))
  , picker :: Element
  , state :: Ref State
  }

type State =
  { shown :: Maybe { entry :: Entry, pairing :: Pairing }
  , pinned :: Maybe (Side /\ LineNumber)
  , lit :: Maybe Partners
  }

embeddedExamples :: Effect (Array Example)
embeddedExamples = do
  json <- byId "data" >>= readText
  maybe (throw "The embedded examples don't parse") pure (readJSON_ json)

makeApp :: Array Chapter -> Effect App
makeApp chapters = do
  state <- Ref.new { shown: Nothing, pinned: Nothing, lit: Nothing }
  pureScriptPane <- byId "pshost" >>= \parent -> readOnlyView { parent, language: Editor.haskell, tipAt: pureScriptTip state }
  goPane <- byId "gohost" >>= \parent -> readOnlyView { parent, language: Editor.go, tipAt: \_ _ -> pure Nothing }
  picker <- byId "picker"
  buttons <- Ref.new []
  pure { chapters, editors: editorFor pureScriptPane goPane, buttons, picker, state }
  where
  pureScriptTip state line column = do
    { shown } <- Ref.read state
    pure (shown >>= \{ entry: { example } } -> tipAt example line column)

  editorFor pureScriptPane goPane = case _ of
    PureScript -> pureScriptPane
    Go -> goPane

-- | A button per example in the rail, and the same examples in the picker phones get.
listChapters :: App -> Effect Unit
listChapters app = do
  list <- byId "list"
  for_ app.chapters \chapter -> do
    heading <- create "h2"
    setText heading chapter.title
    appendTo list heading
    group <- create "optgroup"
    setAttribute group "label" chapter.title
    appendTo app.picker group
    for_ chapter.entries \entry -> do
      button entry >>= appendTo list
      option entry >>= appendTo group
  on "change" app.picker \_ -> pickerValue >>= findEntry app >>> traverse_ (showEntry app)
  where
  button entry = do
    element <- create "button"
    setAttribute element "type" "button"
    setText element entry.label
    on "click" element \_ -> showEntry app entry
    Ref.modify_ (_ <> [ entry.example.name /\ element ]) app.buttons
    pure element

  option entry = do
    element <- create "option"
    setAttribute element "value" entry.example.name
    setText element entry.label
    pure element

  pickerValue = maybe (pure "") Select.value (Select.fromElement app.picker)

findEntry :: App -> String -> Maybe Entry
findEntry app name = Array.find (\entry -> entry.example.name == name) (entries app)

entries :: App -> Array Entry
entries app = app.chapters >>= _.entries

-- | Puts an example in the panes and lights up its first Go line that has a partner.
showEntry :: App -> Entry -> Effect Unit
showEntry app entry = do
  Ref.write { shown: Just { entry, pairing: pairs }, pinned: Nothing, lit: Nothing } app.state
  markCurrentButton
  for_ (Select.fromElement app.picker) (Select.setValue name)
  byId "title" >>= flip setText entry.label
  byId "psfile" >>= flip setText ("src/Ex/" <> name <> ".purs")
  byId "gofile" >>= flip setText (String.joinWith ", " (_.file <$> example.files))
  replaceDocument (app.editors PureScript) { text: example.purs, folds: headerFolds example.purs }
  replaceDocument (app.editors Go) { text: example.go, folds: headerFolds example.go }
  rememberInAddressBar
  for_ (Array.head (mappedLines pairs Go)) \line -> lightUp app Go line DontScroll
  where
  example = entry.example
  name = example.name
  pairs = pairing example.map

  markCurrentButton = do
    buttons <- Ref.read app.buttons
    for_ buttons \(buttonName /\ element) ->
      setAttribute element "aria-current" (show (buttonName == name))

  rememberInAddressBar = void $ try do
    history <- window >>= Window.history
    replaceState (unsafeToForeign unit) (DocumentTitle "") (URL ("#" <> name)) history

data Scrolling = ScrollTheOtherPane | DontScroll

derive instance Eq Scrolling

-- | Marks the partners of a line in both panes, and scrolls the other pane to them when asked.
lightUp :: App -> Side -> LineNumber -> Scrolling -> Effect Unit
lightUp app side line scrolling = do
  state <- Ref.read app.state
  for_ state.shown \{ pairing: pairs } -> do
    let lit = partners pairs side line
    when (lit /= state.lit) do
      Ref.modify_ (_ { lit = lit }) app.state
      mark pairs PureScript (maybe [] _.pureScript lit)
      mark pairs Go (maybe [] _.go lit)
      when (scrolling == ScrollTheOtherPane) (for_ lit (scrollToPartner (other side)))
  where
  mark pairs paneSide litLines = markLines (app.editors paneSide) (lineClasses (mappedLines pairs paneSide) litLines)

  scrollToPartner paneSide lit = for_ (Array.head (linesOn paneSide lit)) \target -> do
    let editor = app.editors paneSide
    viewport <- { lineTop: _, scrollTop: _, height: _ } <$> lineTop editor target <*> scrollTop editor <*> viewportHeight editor
    for_ (scrollFor viewport) (setScrollTop editor)

  linesOn PureScript = _.pureScript
  linesOn Go = _.go

-- | Hovering follows the mouse until a click pins a line; clicking the pinned line again lets go.
wireHover :: App -> Side -> Effect Unit
wireHover app side = do
  host <- byId (hostId side)
  on "mousemove" host \event -> do
    { pinned } <- Ref.read app.state
    when (pinned == Nothing) (lineUnder event >>= traverse_ \line -> lightUp app side line ScrollTheOtherPane)
  on "click" host \event -> lineUnder event >>= traverse_ \line -> do
    { pinned } <- Ref.read app.state
    if pinned == Just (side /\ line) then Ref.modify_ (_ { pinned = Nothing }) app.state
    else do
      Ref.modify_ (_ { pinned = Just (side /\ line) }) app.state
      lightUp app side line ScrollTheOtherPane
  where
  hostId PureScript = "pshost"
  hostId Go = "gohost"

  lineUnder :: Event -> Effect (Maybe LineNumber)
  lineUnder event = for (MouseEvent.fromEvent event) \mouse ->
    lineAt (app.editors side) { x: pixels (MouseEvent.clientX mouse), y: pixels (MouseEvent.clientY mouse) }

  pixels = Pixels <<< toNumber
