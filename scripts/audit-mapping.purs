#!/usr/bin/env gogogo
-- | Checks how the Go lines of dist/data.json are paired with PureScript lines, so that mapping
-- | mistakes show up here instead of in screenshots.
-- |
-- |   gogogo scripts/audit-mapping.purs [data.json]
-- |
-- | Rules:
-- |   opener       A block opener (`if … {`, `} else {`, `case …:`, `for … {`) whose whole body maps
-- |                to one PureScript line other than the opener's. A branch should name its own
-- |                guard, pattern or `else`. A body that starts on the line right after an opener
-- |                ending in `do`, `->` or `=` is fine.
-- |   unmapped-go  A Go line with code but no PureScript line.
-- |
-- | A finding the mapping can't do better on is listed in `exceptions` with its reason. An
-- | exception that matches nothing any more is reported too, so the list can't go stale.
-- | Exits with 1 when anything is reported.
module AuditMapping where

import Script.Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, for_)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Foreign (Foreign)
import Script.Files (readJSONFile, scriptDirectory)

main :: Effect Unit
main = run do
  path <- dataPath
  examples <- examplesIn <$> readJSONFile @Foreign path
  let findings = examples >>= \example -> openers example <> unmapped example
  let judged = judge <$> findings
  let reported = Array.mapMaybe (\{ finding, excusedBy } -> if isNothing excusedBy then Just finding else Nothing) judged
  let used = Array.mapMaybe _.excusedBy judged
  let stale = Array.filter (\exception -> not (Array.elem exception.id used)) exceptionsWithIds
  for_ (Array.groupBy (\a b -> a.example == b.example) reported) \group -> do
    log (NonEmptyArray.head group).example
    for_ group \finding ->
      log ("  [" <> finding.rule <> "] go " <> show finding.goLine <> "  " <> CodeUnits.take 60 finding.text <> "   " <> finding.note)
  for_ stale \{ exception } ->
    log ("stale exception: " <> exception.example <> " " <> exception.rule <> " /" <> Regex.source exception.go <> "/")
  log ("\n" <> show (Array.length reported) <> " findings, " <> show (Array.length findings - Array.length reported) <> " excepted, " <> show (Array.length stale) <> " stale exceptions")
  exit (if Array.length reported + Array.length stale > 0 then 1 else 0) # liftEffect
  where
  dataPath = do
    given <- args # liftEffect
    here <- scriptDirectory
    pure (fromMaybe (here / ".." / "dist" / "data.json") (Array.head given))

  examplesIn json = fromMaybe [] (read_ @(Array Example) json <|> (_.examples <$> read_ @{ examples :: Array Example } json))

  judge finding = { finding, excusedBy: _.id <$> Array.find (excuses finding) exceptionsWithIds }

  excuses finding { exception } =
    exception.example == finding.example && exception.rule == finding.rule && Regex.test exception.go finding.text

  exceptionsWithIds = Array.mapWithIndex (\id exception -> { id, exception }) exceptions

type Example = { name :: String, purs :: String, go :: String, map :: Array (Maybe Int) }

type Finding = { example :: String, rule :: String, goLine :: Int, text :: String, note :: String }

type Exception = { example :: String, rule :: String, go :: Regex, reason :: String }

exceptions :: Array Exception
exceptions =
  [ { example: "InPlace"
    , rule: "opener"
    , go: pattern """^for _, n := range numbers \{$"""
    , reason: "the loop of an inlined foldl stays on the call; its body goes to the lambda"
    }
  , { example: "Closures"
    , rule: "opener"
    , go: pattern """^(for _, rule := range \[\]shared\.Rule\{\{Name: "positive"|\}\}, \{Name: "(small|even)"|\}\}\} \{$)"""
    , reason: "the array of records written in `rules` is spread over the lines of the for_ that loops over it; each function literal's body goes to its lambda"
    }
  , { example: "Closures"
    , rule: "opener"
    , go: pattern """^(rules := \[\]shared\.Rule\{\{Name: "positive"|for _, rule := range rules \{$)"""
    , reason: "the literal `rules limit` builds is hoisted out of both loops; its records go to `rules`, and the loops have no line of their own after it, so the inner one takes the literal's last"
    }
  , { example: "Threads2"
    , rule: "opener"
    , go: pattern """^((Go_IO_Internal_ffi|internal)\.BothUnitImpl\(func\(\) \{|\}, func\(\) \{)$"""
    , reason: "concurrently_'s two actions are written on their own lines; the call that passes them stays on concurrently_"
    }
  , { example: "Quicksort"
    , rule: "opener"
    , go: pattern """^if item <= pivot \{$"""
    , reason: "the scan loop is `partition`'s helper inlined at the Go level; its loop now sits on the `scan` call, but the test inside keeps a line of `quicksort` rather than carrying the helper's"
    }
  , { example: "Routes"
    , rule: "opener"
    , go: pattern """^((Ex_Routes_ffi|routes)\.Serve\((Ex_Routes_ffi|routes)\.Route\{|\}, Done: func)"""
    , reason: "a record of callbacks stays on the call that passes it; each callback's body goes to its lambda"
    }
  , { example: "Sink"
    , rule: "opener"
    , go: pattern """^if i < 1 \|\| i > 100 \{$"""
    , reason: "the branch is the `problem` of a let on another line, inlined; the `if` is the guard's own line"
    }
  , { example: "Poly"
    , rule: "opener"
    , go: pattern """^(if|\} else if) x [<>] "w[24]" \{$"""
    , reason: "the branch returns `low` or `high`, which the call on line 19 passes in"
    }
  , { example: "Apply"
    , rule: "opener"
    , go: pattern """^if i%3 == 0 \{$"""
    , reason: "the append of a fused pipeline stays on the pipeline's first line; the mapped value carries a span to its `map` stage"
    }
  , { example: "NQueens"
    , rule: "opener"
    , go: pattern """^if every \{$"""
    , reason: "the filter's test is the inlined `safeFrom`; the append of the fused concatMap, filter and map stays on the concatMap's line"
    }
  , { example: "Fusion"
    , rule: "opener"
    , go: pattern """^if value > 5 \{$"""
    , reason: "the section `(_ > 5)` that the filter runs has no position of its own, so the `if` stays on the pipeline"
    }
  , { example: "Arrays"
    , rule: "opener"
    , go: pattern """^if len\(more\) > 1 \{$"""
    , reason: "case of `more !! 1`: the bounds test is the index itself, on the case's line"
    }
  , { example: "MaybeEither"
    , rule: "opener"
    , go: pattern """^(case 0:|default:)$"""
    , reason: "case of `safeDiv 10 n`: the switch tests safeDiv's own clauses, the bodies are the outer alternatives"
    }
  , { example: "Poly2"
    , rule: "opener"
    , go: pattern """^if (4 [<=]=? i|"w9" < s|"w9" == s) \{$"""
    , reason: "case of `compare wanted (elementAt middle)`: the comparison is `compare`'s own, so it stays on the case"
    }
  , { example: "RBTree"
    , rule: "opener"
    , go: pattern """^if newKey (<|==) key2? \{$"""
    , reason: "case of `compare newKey key`: the comparison is `compare`'s own, so it stays on the case"
    }
  , { example: "CFold"
    , rule: "opener"
    , go: pattern """^if depth == 0 \{$"""
    , reason: "the guard `isBottom depth` picks `leaf number`, an inlined helper; its body goes to the helper"
    }
  , { example: "Classes"
    , rule: "unmapped-go"
    , go: pattern """^(type Card struct \{|Rank int32|Suit Suit)$"""
    , reason: "a record struct is named after its synonym once all Go is written, when the synonym's line is no longer known"
    }
  , { example: "Classes"
    , rule: "unmapped-go"
    , go: pattern """^(func eqCardConsIntConsSuitNil|scrutinee2? := eqCardConsIntConsSuitNilGet2|tail := scrutinee ==|return eqCardConsIntConsSuitNilGet|func eqCardConsIntConsSuitNilGet2?\(card Card\)|return card\.(Rank|Suit)$|return ra == rb$)"""
    , reason: "Eq for a record is built from Data.Eq's instances for its fields; no line of the example writes it"
    }
  ]
    <> (realProgram <$> [ "Invoice", "Expenses" ])
    <> (valueAndErrorBind <$> [ "Json", "Labels", "Layouts" ])
    <>
      [ { example: "BookShelf"
        , rule: "opener"
        , go: pattern """^(case maybe\.Tag(Just|Nothing):|default: // maybe\.TagNothing|result3 = func\(book shared\.Book\) bool \{)$"""
        , reason: "the branches of a `case` in a handler's do block send the reply, which `handle do` builds, and `writtenBy`'s lambda is on its own line after `maybe`"
        }
      , { example: "Invoice"
        , rule: "opener"
        , go: pattern """^(case "":|case "TENOFF":|default:)$"""
        , reason: "each coupon's branch goes on to encode the invoice, the rest of `invoiceFor`'s do block, which the branches share through a join point"
        }
      , { example: "Invoice"
        , rule: "unmapped-go"
        , go: pattern """^(func invoiceForJoin\w*\(.*|for \{|switch step \{|case shared\.InvoiceForJoinRetryStep:|default: // shared\.InvoiceForJoinAttemptStep|var writer2? (Yoga_Protobuf_Writer_ffi|writer)\.Writer|return invoiceForJoinRetryOrInvoiceForJoinAttempt\(.*)$"""
        , reason: "Yoga.Protobuf.Writer's encodeWith, its retry loop specialised for the invoice: library code, no line of the example"
        }
      , { example: "Expenses"
        , rule: "opener"
        , go: pattern """^(for _, (row|x2) := range (array|b|expenses) \{|if !arraypkg\.Eq\(eq\.EqString, row\.Fields, \[\]string\{""\}\) \{|if arraypkg\.Eq\(eq\.EqInt, mapped, \[\]int32\{4, 2, 2\}\) && every \{|return func\(amount int32\) Expense \{|if result\.Tag == EitherArrayStringFnIntExpenseLeft.*\{|if result4\.Tag == either\.EitherArrayStringIntLeft \{)$"""
        , reason: "traverse's and maximumBy's loops are inlined into the code that calls them, and V's apply checks both sides of `ado` on the line of the `atLine case`"
        }
      , { example: "Expenses"
        , rule: "unmapped-go"
        , go: pattern """^(func reportColumn\(text string\) string \{|return string\(appendReportColumn\(nil, text\)\))$"""
        , reason: "the string-building copy of a where helper is called through a wrapper Iris writes without a line"
        }
      , { example: "Todo"
        , rule: "opener"
        , go: pattern """^hooks\.UseKey\(\[\]key\.KeyCode\{.*\}, appWhile(Browsing|Adding)\(mode, hooks\.ActionUnit\{Action: func\(\w+ hooks\.Env\) \{$"""
        , reason: "Iris puts a useKey that comes after another useKey's multi-line action on the line of `app = component \\_ -> do` instead of its own; the action's body has its own lines"
        }
      , { example: "Todo"
        , rule: "opener"
        , go: pattern """^if props2?\.Selected \{$"""
        , reason: "the `if` of the where helper `pointer`, inlined into the render; its branches carry pointer's line"
        }
      , { example: "Todo"
        , rule: "unmapped-go"
        , go: pattern """^(type Self struct \{|Emit +func\(TodoItemMessage\) hooks\.ActionUnit|Props +hooks\.ActionProps)$"""
        , reason: "Bubbletea.Hooks' Self record at the row's props and message type: a struct of the library's type synonym, which Iris writes without a line"
        }
      ]
  where
  realProgram example =
    { example
    , rule: "unmapped-go"
    , go: pattern """^(type \w+ struct \{|const \(|[A-Z]\w* +[\w\[\]\.\*\(\) ]+|\w+ = iota|\w+(Left|Right)|Right struct\{\}|var No\w+ = \w+\{Tag: maybe\.TagNothing\}|func (Left|Right|Just)\w*\(.*|return (Either|Maybe)\w+\{Tag: .*|func Either\w+FromResults\(.*|if err != nil \{|return (Left|Right)\w*\(.*)$"""
    , reason: "the structs of the program's records and of Either and Maybe at its types, their constructors, and the helper that turns a (value, err) result back into an Either: Iris writes them without a line"
    }

  valueAndErrorBind example =
    { example
    , rule: "opener"
    , go: pattern """^if err != nil \{$"""
    , reason: "a case on an Either result is Go's `value, err := …; if err != nil`: the test is the `case`, its body the `Left` branch"
    }

-- | Block openers whose whole body maps to one PureScript line that isn't the opener's.
openers :: Example -> Array Finding
openers example = Array.catMaybes (Array.mapWithIndex finding goLines)
  where
  goLines = String.split (Pattern "\n") example.go
  pursLines = String.split (Pattern "\n") example.purs
  originOf at = join (Array.index example.map at)

  finding index line = do
    let text = String.trim line
    guardThat (isOpener text)
    opener <- originOf index
    origin <- onlyOne (Array.nub (Array.mapMaybe originOf (bodyLines goLines index)))
    guardThat (origin /= opener && not (opensBlockOnNextLine pursLines opener origin))
    pure
      { example: example.name
      , rule: "opener"
      , goLine: index + 1
      , text
      , note: "→ " <> show opener <> ", body all → " <> show origin <> ": " <> CodeUnits.take 40 (String.trim (fromMaybe "" (Array.index pursLines (origin - 1))))
      }

  onlyOne = case _ of
    [ single ] -> Just single
    _ -> Nothing

-- | Go lines with code but no PureScript line, leaving out the imports.
unmapped :: Example -> Array Finding
unmapped example = (foldl step { inImports: false, found: [] } (Array.mapWithIndex { index: _, line: _ } goLines)).found
  where
  goLines = String.split (Pattern "\n") example.go

  step { inImports, found } { index, line } = do
    let text = String.trim line
    let stillInImports = if text == "import (" then true else if inImports && text == ")" then false else inImports
    let mapped = isJust (join (Array.index example.map index))
    if stillInImports || mapped || not (hasCode text) then { inImports: stillInImports, found }
    else { inImports: stillInImports, found: Array.snoc found { example: example.name, rule: "unmapped-go", goLine: index + 1, text, note: "" } }

isOpener :: String -> Boolean
isOpener text = Regex.test caseLabel text || (endsWithBrace && not (Regex.test declaration text))
  where
  caseLabel = pattern """^(case .*|default.*):(\s*\/\/.*)?$"""
  declaration = pattern """^(func |type |import)"""
  endsWithBrace = CodeUnits.takeRight 1 text == "{"

-- | The lines one level inside the opener at `index`.
bodyLines :: Array String -> Int -> Array Int
bodyLines goLines index = Array.filter oneLevelIn (Array.takeWhile insideBlock (Array.range (index + 1) (Array.length goLines - 1)))
  where
  depth = indentationAt index
  lineAt at = fromMaybe "" (Array.index goLines at)
  indentationAt at = indentation (lineAt at)
  isBlank at = String.trim (lineAt at) == ""
  insideBlock at = isBlank at || indentationAt at > depth
  oneLevelIn at = not (isBlank at) && indentationAt at == depth + 1

opensBlockOnNextLine :: Array String -> Int -> Int -> Boolean
opensBlockOnNextLine pursLines opener origin = origin == nextLine && Regex.test opensBlock (String.trim (fromMaybe "" (Array.index pursLines (opener - 1))))
  where
  nextLine = fromMaybe (-1) (Array.findIndex identity (Array.mapWithIndex (\at line -> at >= opener && String.trim line /= "") pursLines)) + 1
  opensBlock = pattern """(\bdo|->|=)$"""

hasCode :: String -> Boolean
hasCode text = text /= "" && not (Regex.test notCode text)
  where
  notCode = pattern """^(package |import |\(|\)|"|\/\/|\})"""

indentation :: String -> Int
indentation line = CodeUnits.length line - CodeUnits.length (CodeUnits.dropWhile (_ == '\t') line)

pattern :: String -> Regex
pattern source = unsafeRegex source noFlags

guardThat :: Boolean -> Maybe Unit
guardThat condition = if condition then Just unit else Nothing
