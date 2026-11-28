-- | How fast the Go googoo writes runs next to Go written by hand, and how much code each takes.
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
  , Showcase
  , CompilerChecks
  , ShowcaseRun
  , Measure(..)
  , showcaseFor
  , percentOfHandGoIn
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
  { machine: "Best of 5 rounds on Mark's Mac (Apple M5 Max, 18 cores), 2026-11-28; each round runs googoo's program, the same-algorithm Go and the idiomatic Go once, back to back, after a round to warm up. googoo 0.1.18-go.13 with iris-go v0.9.1, Go 1.27.4 with GOEXPERIMENT=simd, GOMAXPROCS unset. Not a quiet machine: other jobs were running, load average about 4 before the run and 8 after it. \"Same algorithm\" is Koka's and Roc's Perceus benchmark ported to plain Go; Roc (alpha) and Koka were timed in an earlier run, with lists for N-queens."
  , timings:
      [ timing "NQueens" "n = 13" 0.391 0.421 (Just 0.315) [ roc 1.47, koka 0.38 ] (Just "With the same algorithm both sides copy a placement to add a queen and stop checking at the first queen that attacks; googoo is a little faster. Idiomatic Go backtracks in one slice and allocates nothing, and beats googoo.")
      , timing "RBTree" "4.2 M inserts" 0.297 2.15 (Just 0.166) [ roc 0.75, koka 0.28 ] (Just "The same-algorithm Go builds a new path of nodes at every insert and spends most of its time collecting garbage; the tree googoo builds is never shared, so googoo updates its nodes in place. A Go programmer would write a mutable tree with parent pointers in the first place, and that is about 1.8 times as fast as googoo.")
      , timing "RBTreeCk" "4.2 M inserts, every 5th tree kept" 1.77 2.09 Nothing [ roc 1.38, koka 0.63 ] (Just "Every kept tree shares nodes with the next, so googoo copies them instead of updating them in place. To keep old versions of a tree, Go needs a persistent tree like this one too: copying a mutable tree at every checkpoint would take quadratic time, so the same-algorithm Go is the idiomatic Go here.")
      , timing "Deriv" "10 derivatives" 0.674 0.687 Nothing [ roc 1.12, koka 0.33 ] (Just "Derivatives share subexpressions, so Go keeps the expression nodes immutable too: the same-algorithm Go is the idiomatic Go here. The two are about as fast.")
      , timing "CFold" "depth 20" 0.131 0.262 (Just 0.097) [ roc 0.094, koka 0.051 ] (Just "The same-algorithm Go allocates a node for every rewrite and is half as fast as googoo. Idiomatic Go relinks and overwrites the nodes in place and is faster than googoo.")
      , timing "Quicksort" "1 M numbers" 0.064 0.095 (Just 0.040) [ { name: "Roc RC1", seconds: 0.070 } ] (Just "The same-algorithm Go is Roc's Lomuto quicksort with a comparison function, and googoo beats it. Idiomatic Go calls slices.Sort, a pattern-defeating quicksort, and is faster than googoo.")
      , timing "SumReadings" "10,000 numbers, summed 100,000 times" 0.074 0.541 Nothing [] (Just simdNote)
      , timing "DotProduct" "10,000 pairs, 100,000 times" 0.148 0.761 Nothing [] (Just simdNote)
      , timing "PricesWithTax" "10,000 prices, 100,000 tax rates" 0.099 0.746 Nothing [] (Just simdNote)
      , timing "HighestAndLowest" "10,000 Ints, 100,000 times" 0.224 0.467 Nothing [] (Just (simdNote <> " PureScript's Int is Go's int, 64 bits, so a NEON vector holds two of them, and NEON has no 64-bit integer max, so each step is a compare and a select. That makes it three times slower than when Int was 32 bits, still twice as fast as the plain loop."))
      ]
  }
  where
  timing example input iris handGo idiomaticGo others note = { example, input, iris, handGo, idiomaticGo, others, note }
  simdNote = "googoo runs the fold on NEON vectors, several lanes and four accumulators at a time (foldLanes in main_neon.go). Go's compiler doesn't vectorize, so the plain loop a Go programmer writes handles one element at a time, waiting for each addition. The arrays are built from the command line's size, so they exist when the fold runs."
  roc seconds = { name: "Roc", seconds }
  koka seconds = { name: "Koka", seconds }

timingFor :: String -> Maybe Timing
timingFor name = Array.find (\timing -> timing.example == name) measured.timings

-- | googoo's speed as a share of hand-written Go's, same algorithm: 100 is as fast, 200 twice as fast.
percentOfHandGo :: Timing -> Int
percentOfHandGo timing = percentOf timing.handGo timing

-- | googoo's speed as a share of idiomatic Go's, when there is idiomatic Go of its own.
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

-- | Yoga's protobuf codec, compiled by googoo, against the code protoc-gen-go writes.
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

-- | A real program, written in PureScript and compiled by googoo, next to the Go a Go programmer
-- | would write for it, timed on the same input, or, where speed isn't the point, with what each
-- | side's compiler checks.
type Showcase =
  { example :: String
  , measure :: Measure
  , runs :: Array ShowcaseRun
  , checks :: Maybe CompilerChecks
  , note :: String
  }

-- | What the compiler makes sure of, on each side.
type CompilerChecks = { go :: Array String, pureScript :: Array String }

-- | What a showcase's numbers count.
data Measure = Seconds | RequestsPerSecond

derive instance Eq Measure

type ShowcaseRun = { input :: String, iris :: Number, handGo :: Number }

showcaseFor :: String -> Maybe Showcase
showcaseFor name = Array.find (\showcase -> showcase.example == name) showcases

showcases :: Array Showcase
showcases =
  [ { example: "BookShelf"
    , measure: RequestsPerSecond
    , runs: [ run "GET /books/2, 50 connections" 92287.0 114798.0, run "GET /books/2, 200 connections" 126740.0 126925.0 ]
    , checks: Nothing
    , note: "Requests per second with oha, median of three 8 second runs on loopback, googoo 0.1.18-go.13 on Mark's Mac, 2026-11-28, with the two servers taking turns at 200 connections. The hand-written server uses net/http's ServeMux and encoding/json. On top of what the Go does, yoga-go-http-om checks that the JSON body has every field at its type and answers a 400 that lists every field that didn't parse."
    }
  , { example: "Invoice"
    , measure: Seconds
    , runs: [ run "an order of 100,000 lines, 1.8 MB" 0.0242 0.0143 ]
    , checks: Nothing
    , note: "The whole program, start to exit: mean of 30 hyperfine runs on Mark's Mac, googoo 0.1.18-go.13, 2026-11-28. The Go uses the code protoc-gen-go writes. Encoding and decoding messages over and over, as a server does, yoga's codec is 1.2 to 4.3 times as fast as protoc-gen-go's (see Libraries against Go's own). A program that encodes one big message once is slower: yoga's writer starts small, and the encoding starts over in a writer twice the size until it fits."
    }
  , { example: "Expenses"
    , measure: Seconds
    , runs: [ run "100,000 rows, 3.4 MB" 0.0247 0.0215 ]
    , checks: Nothing
    , note: "The whole program, start to exit: mean of 30 hyperfine runs on Mark's Mac, googoo 0.1.18-go.13, 2026-11-28. The Go reads the file with encoding/csv and checks dates with time.Parse."
    }
  , { example: "Todo"
    , measure: Seconds
    , runs: []
    , checks: Just
        { go:
            [ "Nothing about message types: a tea.Msg is any, and Update finds out what it got with a type switch at run time."
            , "A message no case matches is silently ignored."
            , "A row has no outputs of its own: it sends toggleMsg and deleteMsg into the program's one message stream, for the list's Update to pick out, and only hears keys the list passes down to it by hand."
            ]
        , pureScript:
            [ "Typed props and messages: a row is a Component { todo, selected } TodoItemMessage."
            , "Exhaustive handling: the case _ of that mountEach gets must answer Toggle and Delete, or it doesn't compile."
            , "A row can only emit its own TodoItemMessage, and only to the handler of the list that mounted it."
            ]
        }
    , note: "A terminal UI, so no speed race: both programs draw the same frames, byte for byte, for the same keys, and both start, draw the first frame and quit in about 7 ms (hyperfine, fastest of 100 runs under script, on Mark's Mac). The Go is Bubble Tea v2 with bubbles' textinput and Lip Gloss, the way the Bubble Tea examples write it: one model, an Update with a type switch, and the row as a model of its own whose messages come back through the program."
    }
  ]
  where
  run input iris handGo = { input, iris, handGo }

-- | googoo's speed as a share of the hand-written Go's: 100 is as fast, 200 twice as fast.
percentOfHandGoIn :: Measure -> ShowcaseRun -> Int
percentOfHandGoIn measure { iris, handGo } = Int.round (100.0 * share)
  where
  share = if measure == RequestsPerSecond then iris / handGo else handGo / iris
