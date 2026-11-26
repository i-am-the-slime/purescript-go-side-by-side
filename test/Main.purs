module Test.Main where

import Prelude

import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple.Nested ((/\))
import Data.Newtype (un)
import Effect (Effect)
import Data.Array as Array
import SideBySide.BenchmarkView (seconds, thousands)
import SideBySide.Benchmarks (Measure(..), codeLines, percentOfHandGo, percentOfHandGoIn, percentOfIdiomaticGo, showcaseFor, timingFor)
import SideBySide.Example (Example, table)
import SideBySide.Files (fileHolding, goFiles, toGlobal, toLocal)
import SideBySide.Header (headerFolds)
import CodeMirror.View (Column(..), LineClass(..), LineNumber(..), MarkClass(..), Pixels(..))
import SideBySide.Highlight (clickLine, hoverCode, hoverLine, initialHighlight)
import SideBySide.Hover (tipAt)
import SideBySide.Pairing (Side(..), lineClasses, linePartners, mappedLines, pairing, spanMarks, spanPartners)
import SideBySide.Scroll (scrollFor)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  pairingSpec
  scrollSpec
  headerSpec
  hoverSpec
  tableSpec
  highlightSpec
  filesSpec
  benchmarksSpec

benchmarksSpec :: Spec Unit
benchmarksSpec = describe "Benchmarks" do
  it "gives googoo's speed as a share of hand-written Go's" do
    percentOfHandGo (timing 0.5 1.0) `shouldEqual` 200
    percentOfHandGo (timing 1.0 0.72) `shouldEqual` 72

  it "gives googoo's speed as a share of idiomatic Go's only where there is idiomatic Go" do
    percentOfIdiomaticGo ((timing 0.5 1.0) { idiomaticGo = Just 0.25 }) `shouldEqual` Just 50
    percentOfIdiomaticGo (timing 0.5 1.0) `shouldEqual` Nothing

  it "has numbers for every benchmark example and none for the others" do
    (Array.length <<< Array.fromFoldable <<< timingFor <$> [ "NQueens", "RBTree", "RBTreeCk", "Deriv", "CFold", "Quicksort", "SumReadings", "DotProduct", "PricesWithTax", "HighestAndLowest", "Prims" ])
      `shouldEqual` [ 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0 ]

  it "counts PureScript lines with code, leaving out the header, imports and comments" do
    codeLines "-- | Doc\nmodule Ex.A (main) where\n\nimport Prelude\nimport Effect (Effect)\n\nmain :: Effect Unit\nmain = pure unit\n"
      `shouldEqual` 2

  it "counts Go lines with code, leaving out the package, the import block and comments" do
    codeLines "package main\n\nimport (\n\t\"fmt\"\n\n\t\"perceus/common\"\n)\n\n// Says hi.\nfunc main() {\n\tfmt.Println(\" & \")\n}\n"
      `shouldEqual` 3

  it "has numbers for every real program" do
    (Array.length <<< Array.fromFoldable <<< showcaseFor <$> [ "BookShelf", "Invoice", "Expenses", "Todo", "NQueens" ])
      `shouldEqual` [ 1, 1, 1, 1, 0 ]

  it "races the programs where speed is the point, and lists what each compiler checks where it isn't" do
    (showcaseFor <$> [ "Expenses", "Todo" ] <#> map \showcase -> Array.null showcase.runs /\ isJust showcase.checks)
      `shouldEqual` [ Just (false /\ false), Just (true /\ true) ]

  it "gives a real program's speed as a share of hand-written Go's, whatever it counts" do
    percentOfHandGoIn Seconds { input: "", iris: 0.02, handGo: 0.03 } `shouldEqual` 150
    percentOfHandGoIn RequestsPerSecond { input: "", iris: 90000.0, handGo: 100000.0 } `shouldEqual` 90

  it "writes short times in milliseconds and long ones in seconds" do
    (seconds <$> [ 0.072, 0.591, 2.25, 3.758 ]) `shouldEqual` [ "72 ms", "591 ms", "2.25 s", "3.76 s" ]

  it "puts commas between the thousands" do
    (thousands <$> [ 143.0, 10835.0, 132000.0, 1000000.0 ]) `shouldEqual` [ "143", "10,835", "132,000", "1,000,000" ]
  where
  timing iris handGo = { example: "X", input: "", iris, handGo, idiomaticGo: Nothing, others: [], note: Nothing }

pairingSpec :: Spec Unit
pairingSpec = describe "Pairing" do
  -- Go lines 2 and 3 come from PureScript line 10, Go line 5 from line 12.
  let pairs = pairing [ Nothing, Just 10, Just 10, Nothing, Just 12 ] []

  it "lights a Go line, its PureScript line and every other Go line from it" do
    linePartners pairs Go (LineNumber 2) `shouldEqual` Just { pureScript: [ LineNumber 10 ], go: [ LineNumber 2, LineNumber 3 ], spans: [] }

  it "lights a PureScript line with all of its Go lines" do
    linePartners pairs PureScript (LineNumber 12) `shouldEqual` Just { pureScript: [ LineNumber 12 ], go: [ LineNumber 5 ], spans: [] }

  it "lights nothing for lines without a partner" do
    linePartners pairs Go (LineNumber 1) `shouldSatisfy` isNothing
    linePartners pairs PureScript (LineNumber 11) `shouldSatisfy` isNothing

  it "lists the lines that have a partner on each side" do
    mappedLines pairs Go `shouldEqual` [ LineNumber 2, LineNumber 3, LineNumber 5 ]
    mappedLines pairs PureScript `shouldEqual` [ LineNumber 10, LineNumber 12 ]

  describe "with code inlined from another line" do
    let inlined = pairing [ Nothing, Just 10, Just 12 ] [ { line: 3, from: 30, to: 50, origin: 11 } ]
    let half = { line: LineNumber 3, from: Column 30, to: Column 50 }

    it "lights the inlined stretch of Go for its PureScript line" do
      linePartners inlined PureScript (LineNumber 11) `shouldEqual` Just { pureScript: [ LineNumber 11 ], go: [], spans: [ half ] }

    it "lights the PureScript line of the stretch under the mouse" do
      spanPartners inlined { line: LineNumber 3, column: Column 35 } `shouldEqual` Just { pureScript: [ LineNumber 11 ], go: [], spans: [ half ] }

    it "lights nothing in code outside the stretch" do
      spanPartners inlined { line: LineNumber 3, column: Column 50 } `shouldSatisfy` isNothing

    it "lights the Go line's own PureScript line from its line number" do
      linePartners inlined Go (LineNumber 3) `shouldEqual` Just { pureScript: [ LineNumber 12 ], go: [ LineNumber 3 ], spans: [] }

    it "counts a PureScript line that only shows up inlined as mapped" do
      mappedLines inlined PureScript `shouldEqual` [ LineNumber 10, LineNumber 11, LineNumber 12 ]

    it "marks the lit stretches as lit" do
      (spanMarks [ half ] <#> \mark -> mark.line /\ mark.from /\ mark.to /\ un MarkClass mark.className)
        `shouldEqual` [ LineNumber 3 /\ Column 30 /\ Column 50 /\ "lit" ]

  it "marks lit lines as lit as well as mapped" do
    (lineClasses [ LineNumber 2, LineNumber 3, LineNumber 5 ] [ LineNumber 5 ] <#> \{ line, className } -> line /\ un LineClass className)
      `shouldEqual` [ LineNumber 2 /\ "mapped", LineNumber 3 /\ "mapped", LineNumber 5 /\ "mapped lit" ]

scrollSpec :: Spec Unit
scrollSpec = describe "Scrolling the other pane" do
  it "stays put when the line is visible" do
    scrollFor { lineTop: Pixels 120.0, scrollTop: Pixels 100.0, height: Pixels 300.0 } `shouldEqual` Nothing

  it "brings a line below the fold a third of the way down" do
    scrollFor { lineTop: Pixels 900.0, scrollTop: Pixels 0.0, height: Pixels 300.0 } `shouldEqual` Just (Pixels 800.0)

  it "brings a line above the top into view, but never past the top" do
    scrollFor { lineTop: Pixels 50.0, scrollTop: Pixels 400.0, height: Pixels 300.0 } `shouldEqual` Just (Pixels 0.0)

headerSpec :: Spec Unit
headerSpec = describe "Folding headers" do
  it "folds a PureScript module header with its imports" do
    headerFolds "module Ex.A where\n\nimport Prelude\nimport Data.Array (length)\n\nmain = pure unit"
      `shouldEqual` [ { from: LineNumber 1, to: LineNumber 4 } ]

  it "folds a multi-line export list and multi-line imports" do
    headerFolds "module Ex.A\n  ( main\n  ) where\n\nimport Data.Maybe\n  ( Maybe(..)\n  )\n\nmain = pure unit"
      `shouldEqual` [ { from: LineNumber 1, to: LineNumber 7 } ]

  it "folds the package clause and import block of every Go file" do
    headerFolds "package main\n\nimport (\n\t\"fmt\"\n)\n\nfunc main() {\n}\n\npackage other\n\nimport \"os\"\n\nvar x = os.Args"
      `shouldEqual` [ { from: LineNumber 1, to: LineNumber 5 }, { from: LineNumber 10, to: LineNumber 12 } ]

  it "leaves a header of one line alone" do
    headerFolds "package main\n\nfunc main() {\n}" `shouldEqual` []

hoverSpec :: Spec Unit
hoverSpec = describe "Hover tips" do
  let
    info =
      { hovers: [ { line: 3, from: 2, to: 8, text: "length :: forall a. Array a -> Int\n\nGet the number of elements." } ]
      , diagnostics: [ { line: 3, from: 4, to: 6, severity: "warning", message: "Unused" } ]
      }

  it "splits the signature from the documentation" do
    (tipAt info (LineNumber 3) (Column 5) <#> \tip -> tip.signature /\ tip.documentation)
      `shouldEqual` Just ("length :: forall a. Array a -> Int" /\ "Get the number of elements.")

  it "adds the diagnostics at the position" do
    (_.diagnostics <$> tipAt info (LineNumber 3) (Column 5)) `shouldEqual` Just [ { severity: "warning", message: "Unused" } ]
    (_.diagnostics <$> tipAt info (LineNumber 3) (Column 2)) `shouldEqual` Just []

  it "has nothing to say about other places" do
    tipAt info (LineNumber 3) (Column 9) `shouldSatisfy` isNothing
    tipAt info (LineNumber 4) (Column 5) `shouldSatisfy` isNothing

tableSpec :: Spec Unit
tableSpec = describe "Chapters" do
  it "keeps only the examples there are, in chapter order, and adds the rest at the end" do
    (table [ example "Zebra", example "Records", example "Prims" ] <#> \chapter -> chapter.title /\ (_.label <$> chapter.entries))
      `shouldEqual` [ "The basics" /\ [ "Int, Number, String, Boolean, Char", "Records are structs" ], "More" /\ [ "Zebra" ] ]
  where
  example :: String -> Example
  example name = { name, purs: "", go: "", map: [], spans: [], files: [], hand: [], hovers: [], diagnostics: [] }

filesSpec :: Spec Unit
filesSpec = describe "Go files" do
  let files = goFiles twoFiles

  it "cuts the Go into its files without the blank line between them" do
    (files <#> \shown -> shown.file /\ shown.text /\ shown.offset)
      `shouldEqual` [ "main.go" /\ "package main\n\nfunc main() {}" /\ 0, "main_scalar.go" /\ "package main\nfunc foldLanes() {}" /\ 4 ]

  it "finds the file that holds a line of the Go side" do
    (fileHolding files <$> [ LineNumber 1, LineNumber 3, LineNumber 5, LineNumber 6 ]) `shouldEqual` [ Just 0, Just 0, Just 1, Just 1 ]

  it "numbers a line within its file and back" do
    (Array.index files 1 >>= \shown -> toLocal shown (LineNumber 6)) `shouldEqual` Just (LineNumber 2)
    (Array.index files 1 <#> \shown -> toGlobal shown (LineNumber 2)) `shouldEqual` Just (LineNumber 6)

  it "has no line of another file" do
    (Array.index files 1 >>= \shown -> toLocal shown (LineNumber 2)) `shouldSatisfy` isNothing
    (Array.index files 0 >>= \shown -> toLocal shown (LineNumber 5)) `shouldSatisfy` isNothing
  where
  twoFiles :: Example
  twoFiles =
    { name: "Simd"
    , purs: ""
    , go: "package main\n\nfunc main() {}\n\npackage main\nfunc foldLanes() {}"
    , map: []
    , spans: []
    , files: [ { file: "main.go", start: 0 }, { file: "main_scalar.go", start: 4 } ]
    , hand: []
    , hovers: []
    , diagnostics: []
    }

highlightSpec :: Spec Unit
highlightSpec = describe "Lighting lines" do
  let pairs = pairing [ Nothing, Just 10, Just 10, Nothing, Just 12 ] []
  let start = initialHighlight pairs

  it "starts with the first paired Go line lit, scrolling nothing" do
    start.lit `shouldEqual` Just { partners: { pureScript: [ LineNumber 10 ], go: [ LineNumber 2, LineNumber 3 ], spans: [] }, scrollTo: Nothing }

  it "follows the mouse and scrolls the other pane" do
    (hoverLine pairs PureScript (LineNumber 12) start).lit `shouldEqual` Just { partners: { pureScript: [ LineNumber 12 ], go: [ LineNumber 5 ], spans: [] }, scrollTo: Just Go }

  it "lights nothing over a line number without partners" do
    (hoverLine pairs Go (LineNumber 4) start).lit `shouldEqual` Nothing

  it "keeps a clicked line lit while the mouse moves on, until it's clicked again" do
    let pinned = clickLine pairs Go (LineNumber 5) start
    (hoverLine pairs Go (LineNumber 2) pinned).lit `shouldEqual` pinned.lit
    let released = clickLine pairs Go (LineNumber 5) pinned
    (hoverLine pairs Go (LineNumber 2) released).lit `shouldEqual` Just { partners: { pureScript: [ LineNumber 10 ], go: [ LineNumber 2, LineNumber 3 ], spans: [] }, scrollTo: Just PureScript }

  it "leaves the lit lines alone over code that wasn't inlined" do
    (hoverCode pairs Go { line: LineNumber 5, column: Column 3 } start).lit `shouldEqual` start.lit
    (hoverCode pairs PureScript { line: LineNumber 12, column: Column 3 } start).lit `shouldEqual` start.lit

  it "lights an inlined stretch of Go under the mouse" do
    let inlined = pairing [ Nothing, Just 10, Just 12 ] [ { line: 3, from: 30, to: 50, origin: 11 } ]
    (hoverCode inlined Go { line: LineNumber 3, column: Column 35 } (initialHighlight inlined)).lit
      `shouldEqual` Just { partners: { pureScript: [ LineNumber 11 ], go: [], spans: [ { line: LineNumber 3, from: Column 30, to: Column 50 } ] }, scrollTo: Just PureScript }
