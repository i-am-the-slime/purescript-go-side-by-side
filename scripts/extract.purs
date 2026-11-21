#!/usr/bin/env gogogo
-- | Compiles every example in a docs-examples project to Go with Iris and writes what the page
-- | shows: the PureScript, the Go, which PureScript line each Go line comes from, and what the
-- | language server says when you hover a name.
-- |
-- |   gogogo scripts/extract.purs <docs-examples project> <data.json>
module Extract where

import Script.Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe, isJust, maybe)
import Data.Newtype (un)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (for)
import Data.Tuple.Nested (type (/\), (/\))
import Go.Bytes as Bytes

main :: Effect Unit
main = run do
  project /\ output <- arguments
  modules <- exampleNames project
  lineFlag <- lineDirectivesFlag
  compiled <- Array.catMaybes <$> for modules (compileExample project lineFlag)
  info <- languageServerInfo project compiled
  write output (writeJSON (withInfo info <$> compiled))
  log (show (Array.length compiled) <> " examples, line directives: " <> fromMaybe "default" lineFlag)
  where
  arguments = do
    given <- args # liftEffect
    case given of
      [ project, output ] -> pure (project /\ output)
      _ -> do
        logError "usage: extract.purs <docs-examples project> <data.json>"
        exit 2 # liftEffect
        pure ("" /\ "")

  withInfo info example = do
    let found = fromMaybe { hovers: [], diagnostics: [] } (Map.lookup example.name info)
    { name: example.name
    , purs: example.purs
    , go: example.go
    , map: example.map
    , files: example.files
    , hovers: found.hovers
    , diagnostics: found.diagnostics
    }

type Compiled =
  { name :: String
  , purs :: String
  , go :: String
  , map :: Array (Maybe Int)
  , files :: Array { file :: String, start :: Int }
  }

-- | Lines are counted from 1, columns from 0 in UTF-16 code units, as CodeMirror and LSP do.
type Hover = { line :: Int, from :: Int, to :: Int, text :: String }

type Diagnostic = { line :: Int, from :: Int, to :: Int, severity :: String, message :: String }

type Info = { hovers :: Array Hover, diagnostics :: Array Diagnostic }

exampleNames :: forall r. String -> Om r () (Array String)
exampleNames project = do
  files <- listDir (examplesDir project)
  pure (Array.sort (Array.mapMaybe (String.stripSuffix (Pattern ".purs")) files))

examplesDir :: String -> String
examplesDir project = pathJoin project "src/Ex"

-- | The Iris that compiles the examples: `EXAMPLES_IRIS`, else `IRIS`, else the one on the PATH.
iris :: forall r. Om r () String
iris = do
  examplesIris <- lookupEnv "EXAMPLES_IRIS" # liftEffect
  scriptIris <- lookupEnv "IRIS" # liftEffect
  pure (fromMaybe "iris" (examplesIris <|> scriptIris))

-- | The Iris whose language server answers the hovers: `IRIS`, else the one on the PATH.
languageServer :: forall r. Om r () String
languageServer = fromMaybe "iris" <$> (lookupEnv "IRIS" # liftEffect)

-- | Asks for a directive before every statement when this Iris can write them.
lineDirectivesFlag :: forall r. Om r () (Maybe String)
lineDirectivesFlag = do
  program <- iris
  help <- x program [ "go", "--help" ]
  pure (if String.contains (Pattern "--line-directives=") help || String.contains (Pattern "--line-directives <") help then Just "--line-directives=every" else Nothing)

------------------------------------------------------------------------------------------------
-- Compiling and pairing lines

compileExample :: forall r. String -> Maybe String -> String -> Om r () (Maybe Compiled)
compileExample project lineFlag name = do
  program <- iris
  mkdirp target
  write (pathJoin target "go.mod") "module example.com/docs\n\ngo 1.27.0\n"
  compiling <- spawnWith program ([ "go", "--entry", "Ex." <> name <> ".main" ] <> Array.fromFoldable lineFlag <> [ target ])
    (_ { cwd = Just project })
  result <- compiling.getResult # liftAff
  if result.exitCode /= Just 0 then do
    logError ("skip " <> name <> ": " <> result.stderr)
    pure Nothing
  else do
    source <- readTextFile (pathJoin (examplesDir project) (name <> ".purs"))
    goFiles <- generatedFiles
    pieces <- Array.catMaybes <$> for goFiles piece
    pure (combine source (Array.sortWith mainFirst pieces))
  where
  target = pathJoin project ("out-map/" <> name)
  origin = "Ex/" <> name <> ".purs"

  generatedFiles = do
    found <- x "find" [ target, "-name", "*.go", "-not", "-path", "*/.spago/*", "-not", "-path", "*_ffi*" ]
    pure (Array.sort (Array.filter (_ /= "") (String.split (Pattern "\n") found)))

  piece path = do
    text <- readTextFile path
    pure
      if String.contains (Pattern origin) text then Just { file: relative path, lines: pairLines origin text }
      else Nothing

  relative path = fromMaybe path (String.stripPrefix (Pattern (target <> "/")) path)

  mainFirst p = (p.file /= "main.go") /\ p.file

  combine source pieces = do
    let joined = foldl append { lines: [], files: [] } pieces
    if Array.null pieces || not (Array.any (isJust <<< _.origin) joined.lines) then Nothing
    else Just
      { name
      , purs: trimEnd source
      , go: String.joinWith "\n" (_.text <$> joined.lines)
      , map: _.origin <$> joined.lines
      , files: joined.files
      }

  append acc p = do
    let separator = if Array.null acc.lines then [] else [ { text: "", origin: Nothing } ]
    let before = acc.lines <> separator
    { lines: before <> p.lines, files: Array.snoc acc.files { file: p.file, start: Array.length before } }

  trimEnd text = maybe text trimEnd (String.stripSuffix (Pattern "\n") text)

type GoLine = { text :: String, origin :: Maybe Int }

type Anchor = { origin :: Int, seen :: Int, indent :: Maybe Int, statement :: Maybe Int }

-- | Each Go line without its `//line` directives, with the PureScript line it comes from.
-- |
-- | A directive anchors the lines after it. Lines at the statement's indentation each count one
-- | line further down the PureScript; deeper lines, and lines closing a bracket, belong to the
-- | statement above them. A closing brace or a blank line ends the anchor, and a directive that
-- | points anywhere but the example (a `.go` file, another module) means "no origin".
pairLines :: String -> String -> Array GoLine
pairLines origin text = dropTrailingBlanks (foldl step { anchor: Nothing, lines: [] } (String.split (Pattern "\n") text)).lines
  where
  step acc line = case directive line of
    Just found -> acc { anchor = if String.contains (Pattern origin) found.file && endsWith origin found.file then Just (anchorAt found.line) else Nothing }
    Nothing ->
      if startsWith "func " line then emit acc acc.anchor Nothing line
      else if startsWith "}" line || line == "" then emit acc Nothing Nothing line
      else case acc.anchor of
        Nothing -> emit acc Nothing Nothing line
        Just anchor -> do
          let depth = leadingTabs line
          let indent = fromMaybe depth anchor.indent
          let opensStatement = depth == indent && not (closesBracket line)
          let statement = if opensStatement then Just (anchor.origin + anchor.seen) else anchor.statement
          emit acc (Just anchor { seen = anchor.seen + 1, indent = Just indent, statement = statement }) (Just (fromMaybe anchor.origin statement)) line

  emit acc anchor lineOrigin line = { anchor, lines: Array.snoc acc.lines { text: line, origin: lineOrigin } }

  anchorAt line = { origin: line, seen: 0, indent: Nothing, statement: Nothing }

  closesBracket line = do
    let trimmed = String.trim line
    startsWith "}" trimmed || startsWith ")" trimmed

  dropTrailingBlanks lines = case Array.unsnoc lines of
    Just { init, last } | last.text == "" -> dropTrailingBlanks init
    _ -> lines

-- | `//line path/to/File.purs:12:3` or `//line path/to/File.purs:12`.
directive :: String -> Maybe { file :: String, line :: Int }
directive text = do
  rest <- String.stripPrefix (Pattern "//line ") text
  let parts = String.split (Pattern ":") rest
  case Array.unsnoc parts of
    Just { init, last } -> case Int.fromString last of
      Just number -> case Array.unsnoc init of
        Just { init: file, last: before } | Just line <- Int.fromString before -> Just { file: String.joinWith ":" file, line }
        _ -> Just { file: String.joinWith ":" init, line: number }
      Nothing -> Nothing
    Nothing -> Nothing

leadingTabs :: String -> Int
leadingTabs line = CodeUnits.length line - CodeUnits.length (CodeUnits.dropWhile (_ == '\t') line)

startsWith :: String -> String -> Boolean
startsWith prefix text = isJust (String.stripPrefix (Pattern prefix) text)

endsWith :: String -> String -> Boolean
endsWith suffix text = isJust (String.stripSuffix (Pattern suffix) text)

------------------------------------------------------------------------------------------------
-- Hover text and diagnostics from Iris's language server

-- | Opens every example in `iris lsp`, asks for a hover on every name, and keeps what comes back.
languageServerInfo :: forall r. String -> Array Compiled -> Om r () (Map String Info)
languageServerInfo project examples = do
  program <- languageServer
  temporary <- fromMaybe "/tmp" <$> (lookupEnv "TMPDIR" # liftEffect)
  scratch <- mkdtemp (pathJoin temporary "side-by-side-lsp-")
  write (pathJoin scratch "initialize") (frame initialize)
  write (pathJoin scratch "requests") (String.joinWith "" (frame <$> ([ initialized ] <> opened <> (_.message <$> questions))))
  write (pathJoin scratch "shutdown") (frame shutdown <> frame exitNotification)
  _ <- cmdWith (session program scratch) (_ { cwd = Just project })
  answers <- messages <$> readTextFile (pathJoin scratch "answers")
  x_ "rm" [ "-rf", scratch ]
  pure (collect answers)
  where
  uriOf name = "file://" <> pathJoin (examplesDir project) (name <> ".purs")

  initialize = writeJSON { jsonrpc: "2.0", id: 0, method: "initialize", params: { rootUri: "file://" <> project, capabilities: {} } }
  initialized = writeJSON { jsonrpc: "2.0", method: "initialized", params: {} }
  shutdown = writeJSON { jsonrpc: "2.0", id: lastId + 1, method: "shutdown" }
  exitNotification = writeJSON { jsonrpc: "2.0", method: "exit" }

  opened = examples <#> \example -> writeJSON
    { jsonrpc: "2.0"
    , method: "textDocument/didOpen"
    , params: { textDocument: { uri: uriOf example.name, languageId: "purescript", version: 1, text: example.purs } }
    }

  questions = Array.mapWithIndex ask (examples >>= \example -> { name: example.name, token: _ } <$> names example.purs)

  ask index { name, token } =
    { id: index + 1
    , name
    , token
    , message: writeJSON
        { jsonrpc: "2.0"
        , id: index + 1
        , method: "textDocument/hover"
        , params: { textDocument: { uri: uriOf name }, position: { line: token.line - 1, character: token.from } }
        }
    }

  lastId = Array.length questions

  -- Sends the requests once the server is initialized, and shuts it down once the last is answered.
  -- The server runs in the project, which is how it finds the Spago workspace.
  session program scratch = String.joinWith "\n"
    [ "set -e"
    , "cd " <> quote project
    , "scratch=" <> quote scratch
    , "rm -f \"$scratch/in\" && mkfifo \"$scratch/in\""
    , quote program <> " lsp --stdio < \"$scratch/in\" > \"$scratch/answers\" 2> /dev/null &"
    , "exec 3> \"$scratch/in\""
    , "cat \"$scratch/initialize\" >&3"
    , waitFor 0
    , "cat \"$scratch/requests\" >&3"
    , waitFor lastId
    , "cat \"$scratch/shutdown\" >&3"
    , "exec 3>&-"
    , "wait"
    ]

  waitFor id = "for i in $(seq 1 1200); do grep -q '\"id\":" <> show id <> ",\"' \"$scratch/answers\" && break; sleep 0.1; done"

  collect answers = foldl (addAnswer answers) Map.empty examples

  addAnswer answers info example = Map.insert example.name
    { hovers: Array.mapMaybe (hoverFor answers) (Array.filter (\q -> q.name == example.name) questions)
    , diagnostics: Array.concatMap (diagnosticsFor example.name) answers
    }
    info

  hoverFor answers question = do
    answer <- Array.find (\message -> message.id == Just question.id) answers
    result <- answer.result
    let text = String.trim result.contents.value
    -- A module name on an import would show the module's whole export list.
    if text == "" || startsWith "module " text then Nothing else Just { line: question.token.line, from: question.token.from, to: question.token.to, text }

  diagnosticsFor name message = case message.params of
    Just params | message.method == Just "textDocument/publishDiagnostics" && params.uri == uriOf name ->
      params.diagnostics <#> \d ->
        { line: d.range.start.line + 1
        , from: d.range.start.character
        , to: if d.range.end.line == d.range.start.line then d.range.end.character else d.range.start.character + 1
        , severity: severityName d.severity
        , message: d.message
        }
    _ -> []

  severityName = case _ of
    Just 1 -> "error"
    Just 2 -> "warning"
    _ -> "info"

type Position = { line :: Int, character :: Int }

type Message =
  { id :: Maybe Int
  , method :: Maybe String
  , result :: Maybe { contents :: { value :: String } }
  , params :: Maybe
      { uri :: String
      , diagnostics :: Array { range :: { start :: Position, end :: Position }, severity :: Maybe Int, message :: String }
      }
  }

-- | A message with the header the protocol puts in front of it.
frame :: String -> String
frame body = "Content-Length: " <> show (Int.round (un Bytes.ByteCount (Bytes.size (Bytes.fromString body)))) <> "\r\n\r\n" <> body

-- | The messages in what the server wrote, leaving out any we don't understand.
messages :: String -> Array Message
messages output = Array.mapMaybe body (String.split (Pattern "Content-Length: ") output)
  where
  body chunk = do
    start <- String.indexOf (Pattern "\r\n\r\n") chunk
    readJSON_ (String.drop (start + 4) chunk)

quote :: String -> String
quote text = "'" <> String.replaceAll (Pattern "'") (String.Replacement "'\\''") text <> "'"

------------------------------------------------------------------------------------------------
-- Names worth hovering

type Token = { line :: Int, from :: Int, to :: Int }

-- | Every name and operator outside strings and comments, except keywords and punctuation.
names :: String -> Array Token
names source = Array.concat (Array.mapWithIndex onLine (String.split (Pattern "\n") source))
  where
  onLine index text = scan (index + 1) (CodeUnits.toCharArray text) 0 []

  scan line chars column found = case Array.index chars column of
    Nothing -> found
    Just c
      | c == '"' -> scan line chars (skipString chars (column + 1)) found
      | c == '-' && Array.index chars (column + 1) == Just '-' -> found
      | isNameStart c -> do
          let end = spanFrom isNameChar chars column
          let word = CodeUnits.fromCharArray (Array.slice column end chars)
          scan line chars end (if Array.elem word keywords then found else Array.snoc found { line, from: column, to: end })
      | isOperatorChar c -> do
          let end = spanFrom isOperatorChar chars column
          let operator = CodeUnits.fromCharArray (Array.slice column end chars)
          scan line chars end (if Array.elem operator punctuation then found else Array.snoc found { line, from: column, to: end })
      | otherwise -> scan line chars (column + 1) found

  skipString chars column = case Array.index chars column of
    Nothing -> column
    Just '"' -> column + 1
    Just '\\' -> skipString chars (column + 2)
    Just _ -> skipString chars (column + 1)

  spanFrom keep chars column = case Array.index chars column of
    Just c | keep c -> spanFrom keep chars (column + 1)
    _ -> column

  isNameStart c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
  isNameChar c = isNameStart c || (c >= '0' && c <= '9') || c == '\''
  isOperatorChar c = String.contains (Pattern (CodeUnits.singleton c)) "!#$%&*+./<=>?@\\^|-~:"

  keywords = [ "module", "where", "import", "let", "in", "do", "ado", "case", "of", "if", "then", "else", "data", "type", "newtype", "class", "instance", "derive", "foreign", "forall", "as", "hiding", "infixl", "infixr", "infix", "true", "false" ]
  punctuation = [ "=", "::", "->", "<-", "=>", "|", "\\", ".", "..", "@" ]
