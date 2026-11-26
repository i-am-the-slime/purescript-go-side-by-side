-- | PureScript on the left, the Go googoo writes for it on the right; hovering a line lights up its partners.
module Main (main) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Effect (Effect)
import Effect.Exception (throw)
import SideBySide.App (app)
import SideBySide.Example (Example, table)
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Yoga.JSON (readJSON_)
import Yoga.React.DOM.Client (createRoot, renderRoot)

main :: Effect Unit
main = do
  examples <- embeddedExamples
  requested <- window >>= Window.location >>= Location.hash
  root <- byId "app" >>= createRoot
  renderRoot root (app { chapters: table examples, requested: String.drop 1 requested })

-- | The extractor's examples, which the build put into the page as JSON.
embeddedExamples :: Effect (Array Example)
embeddedExamples = do
  json <- byId "data" >>= Element.toNode >>> Node.textContent
  maybe (throw "The embedded examples don't parse") pure (readJSON_ json)

byId :: String -> Effect Element
byId id = do
  found <- window >>= Window.document >>= HTMLDocument.toNonElementParentNode >>> getElementById id
  case found of
    Just element -> pure element
    Nothing -> throw ("The page has no #" <> id)
