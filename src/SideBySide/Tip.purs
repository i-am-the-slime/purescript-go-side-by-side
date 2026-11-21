-- | The tooltip for a name: its signature, its documentation and any diagnostics there.
module SideBySide.Tip (tipElement, tipView) where

import Prelude

import Effect (Effect)
import React.Basic.Hooks (JSX)
import SideBySide.Hover (Tip)
import Web.DOM.Document as Document
import Web.DOM.Element (Element)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Yoga.React.DOM.Client (createRoot, renderRoot)
import Yoga.React.DOM.HTML as H

-- | A fresh element with the tip rendered into it, for CodeMirror to place.
tipElement :: Tip -> Effect Element
tipElement tip = do
  document <- window >>= Window.document
  element <- Document.createElement "div" (HTMLDocument.toDocument document)
  root <- createRoot element
  renderRoot root (tipView tip)
  pure element

tipView :: Tip -> JSX
tipView tip = H.div { className: "hover-info" } (signature <> documentation <> diagnostics)
  where
  signature = if tip.signature == "" then [] else [ H.pre { className: "signature" } tip.signature ]
  documentation = if tip.documentation == "" then [] else [ H.div { className: "documentation" } tip.documentation ]
  diagnostics = tip.diagnostics <#> \{ severity, message } -> H.pre { className: "diagnostic " <> severity } message
