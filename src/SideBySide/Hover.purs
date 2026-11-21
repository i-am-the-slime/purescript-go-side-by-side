-- | What the language server said about the names in a pane, found by where the mouse is.
module SideBySide.Hover
  ( Hover
  , Diagnostic
  , Tip
  , tipAt
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..))
import Data.String as String
import CodeMirror.View (Column(..), LineNumber(..))

-- | Lines count from 1, columns from 0, both as the extractor wrote them.
type Hover = { line :: Int, from :: Int, to :: Int, text :: String }

type Diagnostic = { line :: Int, from :: Int, to :: Int, severity :: String, message :: String }

type Tip =
  { from :: Column
  , to :: Column
  , signature :: String
  , documentation :: String
  , diagnostics :: Array { severity :: String, message :: String }
  }

-- | The hover text and diagnostics for the name under a position, if there's anything to say.
tipAt :: forall r. { hovers :: Array Hover, diagnostics :: Array Diagnostic | r } -> LineNumber -> Column -> Maybe Tip
tipAt { hovers, diagnostics } (LineNumber line) (Column column) = case Array.find covers hovers, Array.filter covers diagnostics of
  Nothing, [] -> Nothing
  Just hover, found -> Just { from: Column hover.from, to: Column hover.to, signature: signatureOf hover.text, documentation: documentationOf hover.text, diagnostics: messages found }
  Nothing, found -> Just { from: Column column, to: Column column, signature: "", documentation: "", diagnostics: messages found }
  where
  covers :: forall r. { line :: Int, from :: Int, to :: Int | r } -> Boolean
  covers range = range.line == line && range.from <= column && column <= range.to

  -- The language server puts the signature first and any documentation after a blank line.
  signatureOf text = maybe text (\at -> String.take at text) (String.indexOf (Pattern "\n\n") text)
  documentationOf text = maybe "" (\at -> String.trim (String.drop at text)) (String.indexOf (Pattern "\n\n") text)

  messages = map \{ severity, message } -> { severity, message }
