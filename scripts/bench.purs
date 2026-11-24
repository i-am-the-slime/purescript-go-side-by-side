#!/usr/bin/env gogogo
-- | Times the benchmarks. Every round runs Iris's program, the Go with the same algorithm and the
-- | idiomatic Go (where there is one) once each, one after the other, so that a busy moment hits
-- | them alike. A first round warms up and doesn't count. Prints the median of the rounds and the
-- | load average before and after, and keeps every time in <results dir>/<benchmark>.json.
-- |
-- |   gogogo scripts/bench.purs <Iris bin dir> <same-algorithm Go bin dir> <idiomatic Go bin dir> <results dir> [rounds]
module Bench where

import Script.Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Data.Traversable (for, traverse)
import Script.Files (readJSONFile)

main :: Effect Unit
main = run do
  given <- args # liftEffect
  case given of
    [ irisBin, sameAlgorithmBin, idiomaticBin, results ] -> timeAll { irisBin, sameAlgorithmBin, idiomaticBin, results, rounds: 7 }
    [ irisBin, sameAlgorithmBin, idiomaticBin, results, rounds ] -> timeAll { irisBin, sameAlgorithmBin, idiomaticBin, results, rounds: fromMaybe 7 (Int.fromString rounds) }
    _ -> do
      logError "usage: bench.purs <Iris bin dir> <same-algorithm Go bin dir> <idiomatic Go bin dir> <results dir> [rounds]"
      exit 2 # liftEffect

type Setup = { irisBin :: FilePath, sameAlgorithmBin :: FilePath, idiomaticBin :: FilePath, results :: FilePath, rounds :: Int }

-- | The seconds of every counted round, per program.
type Times = { benchmark :: String, input :: String, iris :: Array Number, sameAlgorithm :: Array Number, idiomatic :: Array Number }

timeAll :: forall r. Setup -> Om r () Unit
timeAll setup = do
  mkdirp setup.results
  loadBefore <- loadAverage
  log ("load before: " <> loadBefore)
  programs <- for benchmarks (programsOf setup)
  _ <- oneRound programs
  rounds <- for (Array.range 1 setup.rounds) \round -> do
    log ("round " <> show round)
    oneRound programs
  loadAfter <- loadAverage
  log ("load after: " <> loadAfter)
  write (setup.results / "load-before.txt") (loadBefore <> "\n")
  write (setup.results / "load-after.txt") (loadAfter <> "\n")
  for_ (Array.mapWithIndex (timesOf rounds) programs) \times -> do
    write (setup.results / (times.benchmark <> ".json")) (writeJSON times)
    log (summaryLine times)
  where
  timesOf rounds index program =
    { benchmark: program.benchmark
    , input: program.input
    , iris: secondsAt index _.iris rounds
    , sameAlgorithm: secondsAt index _.sameAlgorithm rounds
    , idiomatic: Array.mapMaybe (\round -> _.idiomatic =<< Array.index round index) rounds
    }

  secondsAt index field rounds = Array.mapMaybe (\round -> field <$> Array.index round index) rounds

-- | The benchmarks and the size each one runs at.
benchmarks :: Array { benchmark :: String, input :: String }
benchmarks =
  [ { benchmark: "NQueens", input: "13" }
  , { benchmark: "RBTree", input: "4200000" }
  , { benchmark: "RBTreeCk", input: "4200000" }
  , { benchmark: "Deriv", input: "10" }
  , { benchmark: "CFold", input: "20" }
  , { benchmark: "Quicksort", input: "1000000" }
  , { benchmark: "SumReadings", input: "10000" }
  , { benchmark: "DotProduct", input: "10000" }
  , { benchmark: "PricesWithTax", input: "10000" }
  , { benchmark: "HighestAndLowest", input: "10000" }
  ]

type Programs = { benchmark :: String, input :: String, iris :: String, sameAlgorithm :: String, idiomatic :: Maybe String }

programsOf :: forall r. Setup -> { benchmark :: String, input :: String } -> Om r () Programs
programsOf setup { benchmark, input } = do
  hasIdiomatic <- fileExists (setup.idiomaticBin / benchmark)
  pure
    { benchmark
    , input
    , iris: setup.irisBin / benchmark
    , sameAlgorithm: setup.sameAlgorithmBin / benchmark
    , idiomatic: if hasIdiomatic then Just (setup.idiomaticBin / benchmark) else Nothing
    }

-- | Every benchmark once, its programs back to back.
oneRound :: forall r. Array Programs -> Om r () (Array { iris :: Number, sameAlgorithm :: Number, idiomatic :: Maybe Number })
oneRound = traverse timeOnce
  where
  timeOnce programs = do
    seconds <- hyperfineOnce (commandLine programs.input <$> ([ programs.iris, programs.sameAlgorithm ] <> Array.fromFoldable programs.idiomatic))
    pure
      { iris: fromMaybe 0.0 (Array.index seconds 0)
      , sameAlgorithm: fromMaybe 0.0 (Array.index seconds 1)
      , idiomatic: Array.index seconds 2
      }

  commandLine input program = program <> " " <> input

-- | Wall-clock seconds of one run of each command, in order.
hyperfineOnce :: forall r. Array String -> Om r () (Array Number)
hyperfineOnce commands = do
  let report = "/private/tmp/claude-501/-Users-mark-Developer/6b879e15-cbd5-43a2-bd86-225dca16f6f0/scratchpad/bench-once.json"
  _ <- x "hyperfine" ([ "-N", "--runs", "1", "--output=null", "--style=none", "--export-json", report ] <> commands)
  found <- readJSONFile @{ results :: Array { measurements :: Array { time_wall_clock :: { value :: Number } } } } report
  pure (Array.mapMaybe (map _.time_wall_clock.value <<< Array.head <<< _.measurements) found.results)

loadAverage :: forall r. Om r () String
loadAverage = String.trim <$> x "sysctl" [ "-n", "vm.loadavg" ]

summaryLine :: Times -> String
summaryLine times = String.joinWith "\t"
  ( [ times.benchmark, seconds (median times.iris), seconds (median times.sameAlgorithm) ]
      <> (if Array.null times.idiomatic then [ "-" ] else [ seconds (median times.idiomatic) ])
  )
  where
  seconds value = toStringWith (fixed 4) value

median :: Array Number -> Number
median values = fromMaybe 0.0 (Array.index (Array.sort values) (Array.length values `div` 2))
