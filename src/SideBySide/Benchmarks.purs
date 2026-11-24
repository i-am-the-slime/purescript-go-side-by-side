-- | How fast the Go Iris writes runs next to Go written by hand, and how much code each takes.
module SideBySide.Benchmarks
  ( Timing
  , Runner
  , Measured
  , measured
  , timingFor
  , percentOfHandGo
  , percentOfIdiomaticGo
  , codeLines
  , HttpRun
  , httpRuns
  , ProtobufRun
  , protobufRuns
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..))
import Data.String as String

-- | Wall-clock seconds, median of a few hyperfine runs, for one example's program. `handGo` runs
-- | the same algorithm as the PureScript; `idiomaticGo`, if any, is how a Go programmer would
-- | write it instead. Without one, the same-algorithm Go is already that.
type Timing =
  { example :: String
  , input :: String
  , iris :: Number
  , handGo :: Number
  , idiomaticGo :: Maybe Number
  , others :: Array Runner
  , note :: Maybe String
  }

-- | Another language's version of the same benchmark, for reference.
type Runner = { name :: String, seconds :: Number }

type Measured = { machine :: String, timings :: Array Timing }

-- | The Perceus benchmarks (Koka's and Roc's), ported to PureScript and to plain Go.
measured :: Measured
measured =
  { machine: "Median of 7 hyperfine runs on Mark's Mac, Iris 0.1.17-go.3 with iris-go v0.4.0, Go 1.27.4 with GOEXPERIMENT=simd, 2026-11-23, with the machine busy (load average 5 to 8). Roc (alpha) and Koka were timed in an earlier run, with lists for N-queens."
  , timings:
      [ timing "NQueens" "n = 13" 0.471 0.448 [ roc 1.47, koka 0.38 ] (Just "Both sides copy a placement to add a queen, and both stop checking at the first queen that attacks.")
      , timing "RBTree" "4.2 M inserts" 0.358 2.19 [ roc 0.75, koka 0.28 ] (Just "Hand Go allocates a new node at every step and spends most of its time collecting garbage (14 s of CPU for 2.2 s on the clock); the tree Iris builds is never shared, so it updates its nodes in place.")
      , timing "RBTreeCk" "4.2 M inserts, every 5th tree kept" 1.03 2.16 [ roc 1.38, koka 0.63 ] (Just "Every kept tree shares nodes with the next, so Iris copies them instead of updating them in place, as hand Go does at every step. Keeping the trees takes an array, which Iris appends to in place.")
      , timing "Deriv" "10 derivatives" 0.800 0.694 [ roc 1.12, koka 0.33 ] Nothing
      , timing "CFold" "depth 20" 0.152 0.278 [ roc 0.094, koka 0.051 ] Nothing
      , timing "Quicksort" "1 M numbers" 0.054 0.099 [ { name: "Roc RC1", seconds: 0.070 } ] Nothing
      ]
  }
  where
  timing example input iris handGo others note = { example, input, iris, handGo, idiomaticGo: Nothing, others, note }
  roc seconds = { name: "Roc", seconds }
  koka seconds = { name: "Koka", seconds }

timingFor :: String -> Maybe Timing
timingFor name = Array.find (\timing -> timing.example == name) measured.timings

-- | Iris's speed as a share of hand-written Go's, same algorithm: 100 is as fast, 200 twice as fast.
percentOfHandGo :: Timing -> Int
percentOfHandGo timing = percentOf timing.handGo timing

-- | Iris's speed as a share of idiomatic Go's, when there is idiomatic Go of its own.
percentOfIdiomaticGo :: Timing -> Maybe Int
percentOfIdiomaticGo timing = (_ `percentOf` timing) <$> timing.idiomaticGo

percentOf :: Number -> Timing -> Int
percentOf goSeconds timing = Int.round (100.0 * goSeconds / timing.iris)

-- | Lines with code on them: not blank, not a comment, not the module or package line, and not
-- | an import.
codeLines :: String -> Int
codeLines source = (foldl count { inImports: false, lines: 0 } (String.trim <$> String.split (Pattern "\n") source)).lines
  where
  count acc line
    | line == "import (" = acc { inImports = true }
    | acc.inImports = acc { inImports = line /= ")" }
    | line == "" || Array.any (startsWith line) headers = acc
    | otherwise = acc { lines = acc.lines + 1 }

  headers = [ "--", "//", "module ", "package ", "import " ]

  startsWith line prefix = isJust (String.stripPrefix (Pattern prefix) line)

-- | Requests per second, more is better.
type HttpRun = { concurrency :: Int, yoga :: Number, handGo :: Number }

-- | yoga-go-http-om against a hand-written net/http server answering the same route.
httpRuns :: Array HttpRun
httpRuns =
  [ { concurrency: 50, yoga: 108000.0, handGo: 120000.0 }
  , { concurrency: 200, yoga: 132000.0, handGo: 134000.0 }
  ]

-- | Nanoseconds per operation, less is better.
type ProtobufRun = { message :: String, direction :: String, yoga :: Number, protocGenGo :: Number }

-- | Yoga's protobuf codec, compiled by Iris, against the code protoc-gen-go writes.
protobufRuns :: Array ProtobufRun
protobufRuns =
  [ run "nested" "encode" 143.0 618.0
  , run "nested" "decode" 338.0 713.0
  , run "repeated" "encode" 10779.0 23714.0
  , run "repeated" "decode" 19616.0 43433.0
  , run "wide" "encode" 244.0 360.0
  , run "wide" "decode" 344.0 400.0
  ]
  where
  run message direction yoga protocGenGo = { message, direction, yoga, protocGenGo }
