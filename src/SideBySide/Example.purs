-- | The examples the extractor wrote, and the chapters they're told in.
module SideBySide.Example
  ( Example
  , GoFile
  , HandFile
  , GoSpan
  , Chapter
  , Entry
  , chapters
  , table
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe, isNothing)
import SideBySide.Hover (Diagnostic, Hover)

type Example =
  { name :: String
  , purs :: String
  , go :: String
  , map :: Array (Maybe Int)
  , spans :: Array GoSpan
  , files :: Array GoFile
  , hand :: Array HandFile
  , hovers :: Array Hover
  , diagnostics :: Array Diagnostic
  }

type GoFile = { file :: String, start :: Int }

-- | Go written by hand to do what the example does, to compare with what googoo writes.
type HandFile = { file :: String, text :: String }

-- | Columns `from` up to `to` of a Go line that come from another PureScript line than the line
-- | itself, such as a `let` googoo inlined. Lines count from 1, columns from 0 in UTF-16 code units.
type GoSpan = { line :: Int, from :: Int, to :: Int, origin :: Int }

type Chapter = { title :: String, entries :: Array Entry }

type Entry = { label :: String, example :: Example }

-- | The chapters with the examples that exist, plus a last chapter for any example no chapter names.
table :: Array Example -> Array Chapter
table examples = Array.filter (not Array.null <<< _.entries) (map present chapters <> [ rest ])
  where
  present { title, entries } = { title, entries: Array.mapMaybe entry entries }
  entry { name, label } = { label, example: _ } <$> Array.find (\example -> example.name == name) examples
  rest = { title: "More", entries: (\example -> { label: example.name, example }) <$> unnamed }
  unnamed = Array.filter (\example -> isNothing (Array.find (\{ name } -> name == example.name) named)) examples
  named = chapters >>= _.entries

chapters :: Array { title :: String, entries :: Array { name :: String, label :: String } }
chapters =
  [ { title: "Real programs"
    , entries:
        [ e "BookShelf" "An HTTP API"
        , e "Invoice" "Protobuf in, protobuf out"
        , e "Expenses" "A CSV report"
        , e "Todo" "A terminal UI with Bubble Tea"
        ]
    }
  , { title: "The basics"
    , entries:
        [ e "Prims" "Int, Number, String, Boolean, Char"
        , e "Constants" "Constants"
        , e "Funcs" "Functions and partial application"
        , e "Records" "Records are structs"
        , e "Data" "Data types and case"
        , e "Newtype" "Newtypes disappear"
        , e "MaybeEither" "Maybe and Either"
        , e "MaybeInt" "Maybe Int"
        , e "Layouts" "Layouts"
        , e "Classes" "Type classes"
        , e "Poly" "Polymorphic functions"
        , e "Poly2" "Polymorphic functions, again"
        , e "Closures" "Closures"
        , e "Arrays" "Arrays are slices"
        , e "Recursion" "Recursion and tail calls"
        , e "LetWhere" "let and where"
        , e "Effects" "Effects and Refs"
        , e "Apply" "Apply"
        ]
    }
  , { title: "Loops, arrays and memory"
    , entries:
        [ e "Fusion" "A pipeline is one loop"
        , e "InPlace" "Appending in place"
        , e "Reuse" "Reusing data"
        , e "Reuse2" "Reusing data, again"
        , e "Fields" "Record fields as variables"
        , e "Fields2" "Record fields, again"
        , e "Simd" "SIMD"
        , e "ST" "ST arrays"
        , e "ST2" "ST arrays, prefix sums"
        , e "ST3" "ST arrays, again"
        ]
    }
  , { title: "What compiles away"
    , entries: [ e "Lenses" "Lenses", e "Sink" "lets move into branches", e "Sink2" "lets that stay" ]
    }
  , { title: "Libraries and foreign code"
    , entries:
        [ e "Int64" "Int64 and UInt64"
        , e "Aff" "Aff fibers"
        , e "Threads" "Go.IO threads"
        , e "Threads2" "Go.IO threads, again"
        , e "Json" "JSON with yoga-json"
        , e "Ffi" "Foreign code"
        ]
    }
  , { title: "Benchmarks against hand-written Go"
    , entries:
        [ e "NQueens" "N-queens: arrays"
        , e "RBTree" "Red-black tree"
        , e "RBTreeCk" "Red-black tree, shared"
        , e "Deriv" "Symbolic derivatives"
        , e "CFold" "Constant folding"
        , e "Quicksort" "Quicksort in ST"
        , e "SumReadings" "SIMD: a sum"
        , e "DotProduct" "SIMD: a dot product"
        , e "PricesWithTax" "SIMD: map and sum"
        , e "HighestAndLowest" "SIMD: highest and lowest Int"
        ]
    }
  ]
  where
  e name label = { name, label }
