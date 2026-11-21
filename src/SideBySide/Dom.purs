-- | The few DOM operations the page needs.
module SideBySide.Dom
  ( byId
  , create
  , appendTo
  , setText
  , setAttribute
  , on
  , readText
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Web.DOM.Document as Document
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.NonElementParentNode (getElementById)
import Web.Event.Event (Event, EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

-- | The element with this id, which the page must have.
byId :: String -> Effect Element
byId id = do
  found <- window >>= Window.document >>= HTMLDocument.toNonElementParentNode >>> getElementById id
  case found of
    Just element -> pure element
    Nothing -> throw ("The page has no #" <> id)

create :: String -> Effect Element
create tag = window >>= Window.document >>= HTMLDocument.toDocument >>> Document.createElement tag

appendTo :: Element -> Element -> Effect Unit
appendTo parent child = void (Node.appendChild (Element.toNode child) (Element.toNode parent))

setText :: Element -> String -> Effect Unit
setText element text = Node.setTextContent text (Element.toNode element)

readText :: Element -> Effect String
readText element = Node.textContent (Element.toNode element)

setAttribute :: Element -> String -> String -> Effect Unit
setAttribute element name value = Element.setAttribute name value element

on :: String -> Element -> (Event -> Effect Unit) -> Effect Unit
on name element handle = do
  listener <- eventListener handle
  addEventListener (EventType name) listener false (Element.toEventTarget element)
