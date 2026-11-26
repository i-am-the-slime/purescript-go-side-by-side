-- | The numbers beside an example that is also a benchmark, and the page of library benchmarks.
module SideBySide.BenchmarkView
  ( benchmarkPanel
  , showcasePanel
  , librariesView
  , seconds
  , thousands
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import React.Basic.Hooks (JSX)
import SideBySide.Benchmarks (HttpRun, Measure(..), ProtobufRun, Showcase, Timing, codeLines, httpRuns, measured, percentOfHandGo, percentOfHandGoIn, percentOfIdiomaticGo, protobufRuns)
import SideBySide.Example (Example)
import Yoga.React.DOM (text)
import Yoga.React.DOM.HTML as H
import Yoga.React.DOM.Internal (css)

-- | How fast the Go googoo writes for the example runs next to hand-written Go, and how much code
-- | each side took.
benchmarkPanel :: Example -> Timing -> JSX
benchmarkPanel example timing = H.section { className: "bench", "aria-label": "Benchmark" }
  [ H.div { className: "speed" } (speeds >>= speed)
  , H.div { className: "bars", role: "list", "aria-label": "Run time, " <> timing.input <> ", shorter is faster" }
      (bar <$> runs)
  , H.div { className: "size" }
      ( [ H.span { className: "caption" } "Lines of code"
        , H.span {} [ H.b {} (show (codeLines example.purs)), text " PureScript" ]
        , goLines sameAlgorithmLabel sameAlgorithmFiles
        ] <> (if Array.null idiomaticFiles then [] else [ goLines "Go, idiomatic" idiomaticFiles ])
      )
  , H.p { className: "note" }
      [ H.span {} (timing.input <> ". " <> fromMaybe "" timing.note)
      , H.span { className: "machine" } measured.machine
      ]
  ]
  where
  speeds = case percentOfIdiomaticGo timing of
    Just idiomatic -> [ percentOfHandGo timing /\ "of Go's speed, same algorithm", idiomatic /\ "of idiomatic Go's" ]
    Nothing -> [ percentOfHandGo timing /\ "of Go's speed, same algorithm, which is idiomatic Go here" ]

  speed (percent /\ against) =
    [ H.strong {} (show percent <> "%")
    , H.span {} against
    , H.span { className: verdictClass percent } (verdict percent)
    ]

  verdict percent
    | percent > 105 = "faster"
    | percent < 95 = "slower"
    | otherwise = "about the same"

  verdictClass percent = if percent < 95 then "verdict slower" else "verdict"

  sameAlgorithmFiles = Array.filter (not isIdiomatic) example.hand
  idiomaticFiles = Array.filter isIdiomatic example.hand
  isIdiomatic file = isJust (String.stripPrefix (Pattern idiomaticDirectory) file.file)

  sameAlgorithmLabel = if Array.null idiomaticFiles then "Go by hand" else "Go, same algorithm"

  goLines label files = H.span {} [ H.b {} (show (sum (codeLines <<< _.text <$> files))), text (" " <> label) ]

  -- combine.purs files the idiomatic Go under this name.
  idiomaticDirectory = "idiomatic/"

  runs =
    [ { name: "googoo → Go", seconds: timing.iris, kind: "iris" }
    , { name: sameAlgorithmLabel, seconds: timing.handGo, kind: "go" }
    ]
      <> (Array.fromFoldable timing.idiomaticGo <#> \idiomatic -> { name: "Go, idiomatic", seconds: idiomatic, kind: "go" })
      <> (timing.others <#> \other -> { name: other.name, seconds: other.seconds, kind: "other" })

  longest = fromMaybe 1.0 (maximum (_.seconds <$> runs))

  bar run = H.div { className: "run " <> run.kind, role: "listitem", title: run.name <> ": " <> seconds run.seconds }
    [ H.span { className: "name" } run.name
    , H.span { className: "track" } [ H.i { style: css { width: show (100.0 * run.seconds / longest) <> "%" } } ([] :: Array JSX) ]
    , H.span { className: "value" } (seconds run.seconds)
    ]

-- | How much code a real program takes in PureScript, in the Go googoo writes for it and in Go
-- | written by hand, and how fast the two Gos run.
showcasePanel :: Example -> Showcase -> JSX
showcasePanel example showcase = H.section { className: "bench", "aria-label": "Real program" } $
  speedsOrChecks <>
  [ H.div { className: "size" }
      [ H.span { className: "caption" } "Lines of code"
      , H.span {} [ H.b {} (show (codeLines example.purs)), text " PureScript" ]
      , H.span {} [ H.b {} (show (sum (codeLines <<< _.text <$> example.hand))), text " Go by hand" ]
      , H.span {} [ H.b {} (show (codeLines example.go)), text " Go from googoo" ]
      ]
  , H.p { className: "note" } [ H.span {} showcase.note ]
  ]
  where
  speedsOrChecks = case showcase.checks of
    Just checks -> [ compilerChecks checks ]
    Nothing ->
      [ H.div { className: "speed" } (showcase.runs >>= speed)
      , H.div { className: "bars", role: "list", "aria-label": barsLabel } (showcase.runs >>= bars)
      ]

  compilerChecks { go, pureScript } = H.div { className: "checks" }
    [ checkList "What Go's compiler checks" go
    , checkList "What PureScript's compiler checks" pureScript
    ]

  checkList caption items = H.div {}
    [ H.span { className: "caption" } caption
    , H.ul {} (items <#> \item -> H.li {} item)
    ]

  speed run = do
    let percent = percentOfHandGoIn showcase.measure run
    [ H.strong {} (show percent <> "%"), H.span {} ("of Go's speed, " <> run.input) ]

  barsLabel = if showcase.measure == RequestsPerSecond then "Requests per second, longer is faster" else "Run time, shorter is faster"

  bars run =
    [ bar run.input { name: "googoo → Go", value: run.iris, kind: "iris" } (longest run)
    , bar run.input { name: "Go by hand", value: run.handGo, kind: "go" } (longest run)
    ]

  longest run = max run.iris run.handGo

  bar input entry most = H.div { className: "run " <> entry.kind, role: "listitem", title: entry.name <> ", " <> input <> ": " <> shown entry.value }
    [ H.span { className: "name" } entry.name
    , H.span { className: "track" } [ H.i { style: css { width: show (100.0 * entry.value / most) <> "%" } } ([] :: Array JSX) ]
    , H.span { className: "value" } (shown entry.value)
    ]

  shown value = if showcase.measure == RequestsPerSecond then thousands value <> "/s" else seconds value

-- | HTTP and protobuf libraries written in PureScript, compiled by googoo, against their usual Go
-- | counterparts.
librariesView :: JSX
librariesView = H.div { className: "libraries" }
  [ H.p { className: "lede" } "Two libraries written in PureScript and compiled by googoo, against what Go programmers would use instead. No line pairing here: these are whole libraries."
  , H.section {}
      [ H.h3 {} "HTTP server: yoga-go-http-om vs net/http"
      , H.p { className: "note" } "Requests per second for the same route, more is better. Speed is yoga's as a share of net/http's. From yoga-go-http-om's README: oha on loopback, median of three 10 second runs, timed with an earlier googoo than this page's."
      , table [ "Connections", "yoga-go-http-om", "net/http by hand", "Speed" ] (httpRow <$> httpRuns)
      ]
  , H.section {}
      [ H.h3 {} "Protobuf: yoga vs protoc-gen-go"
      , H.p { className: "note" } "Nanoseconds per message, less is better. Speed is yoga's as a share of protoc-gen-go's: 200% is twice as fast. From yoga-protobuf's README: median of seven runs, timed with googoo 0.1.17-go.2."
      , table [ "Message", "yoga (googoo)", "protoc-gen-go", "Speed" ] (protobufRow <$> protobufRuns)
      ]
  ]
  where
  table headings rows = H.table {}
    [ H.thead {} [ H.tr {} (headings <#> \heading -> H.th {} heading) ]
    , H.tbody {} rows
    ]

  httpRow :: HttpRun -> JSX
  httpRow run = H.tr {}
    [ H.th {} ("c = " <> show run.concurrency)
    , H.td {} (thousands run.yoga <> " req/s")
    , H.td {} (thousands run.handGo <> " req/s")
    , H.td {} (ratio (run.yoga / run.handGo))
    ]

  protobufRow :: ProtobufRun -> JSX
  protobufRow run = H.tr {}
    [ H.th {} (run.message <> ", " <> run.direction)
    , H.td {} (thousands run.yoga <> " ns")
    , H.td {} (thousands run.protocGenGo <> " ns")
    , H.td {} (ratio (run.protocGenGo / run.yoga))
    ]

  ratio share = H.span { className: if share < 0.95 then "verdict slower" else "verdict" } (show (Int.round (100.0 * share)) <> "%")

-- | Milliseconds below a second, seconds with two decimals above.
seconds :: Number -> String
seconds value
  | value < 1.0 = show (Int.round (value * 1000.0)) <> " ms"
  | otherwise = show (hundredths / 100) <> "." <> twoDigits (hundredths `mod` 100) <> " s"
  where
  hundredths = Int.round (value * 100.0)
  twoDigits n = if n < 10 then "0" <> show n else show n

-- | A whole number with commas between the thousands.
thousands :: Number -> String
thousands value = CodeUnits.fromCharArray (Array.reverse (Array.concat (Array.mapWithIndex withComma fromTheRight)))
  where
  fromTheRight = Array.reverse (CodeUnits.toCharArray (show (Int.round value)))
  withComma index digit = if index > 0 && index `mod` 3 == 0 then [ ',', digit ] else [ digit ]
