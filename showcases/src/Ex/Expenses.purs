module Ex.Expenses (main) where

import Prelude

import Control.Monad.Except (ExceptT(..), except, runExceptT, withExceptT)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (either)
import Data.Foldable (all, for_, maximumBy, sum)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype, un)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Validation.Semigroup (V, invalid, toEither)
import Effect (Effect)
import Effect.Console (error, log)
import Go.FilePath (FilePath(..))
import Go.OS (ExitCode(..), FSError, exit, readFile)

-- | Reads a month of expenses and prints what went where, or every row that's wrong.
main :: Effect Unit
main = runExceptT expenseReport >>= either complainAndExit log

expenseReport :: ExceptT Failure Effect String
expenseReport = do
  csv <- readFile expensesFile # ExceptT # withExceptT CouldNotRead
  expenses <- validExpensesIn csv # toEither # except # withExceptT InvalidRows
  pure (report (summarise expenses))
  where
  expensesFile = FilePath "expenses.csv"

data Failure = CouldNotRead FSError | InvalidRows (Array Problem)

type Problem = { line :: LineNumber, complaint :: String }

complainAndExit :: Failure -> Effect Unit
complainAndExit failure = do
  for_ (complaints failure) error
  exit (ExitCode 1)
  where
  complaints = case _ of
    CouldNotRead reason -> [ show reason ]
    InvalidRows problems -> problems <#> \{ line, complaint } -> "line " <> show (un LineNumber line) <> ": " <> complaint

------------------------------------------------------------------------------------------------
-- Checking every row, keeping every problem

type Expense = { date :: Date, category :: Category, amount :: Cents, note :: String }

-- | Every row as an expense, or every problem of every row.
validExpensesIn :: String -> V (Array Problem) (Array Expense)
validExpensesIn = rowsOf >>> traverse expense

expense :: Row -> V (Array Problem) Expense
expense { line, fields } = atLine case fields of
  [ dateField, categoryField, amountField, note ] -> ado
    date <- dateFrom dateField
    category <- categoryFrom categoryField
    amount <- amountFrom amountField
    in { date, category, amount, note }
  _ -> complaint ("has " <> show (Array.length fields) <> " fields, not 4")
  where
  atLine = lmap (map { line, complaint: _ })

type Row = { line :: LineNumber, fields :: Array String }

type Checked = V (Array String)

complaint :: forall a. String -> Checked a
complaint = invalid <<< pure

-- | The rows under the header, numbered as an editor numbers them, without empty lines.
rowsOf :: String -> Array Row
rowsOf = String.split (Pattern "\n") >>> Array.mapWithIndex numbered >>> Array.drop 1 >>> Array.filter hasText
  where
  numbered index text = { line: LineNumber (index + 1), fields: String.split (Pattern ",") text }
  hasText row = row.fields /= [ "" ]

dateFrom :: String -> Checked Date
dateFrom text = if looksLikeADate then pure (Date text) else complaint (show text <> " is not a date like 2026-11-24")
  where
  looksLikeADate = map String.length parts == [ 4, 2, 2 ] && all isNumber parts
  parts = String.split (Pattern "-") text

categoryFrom :: String -> Checked Category
categoryFrom = case _ of
  "groceries" -> pure Groceries
  "rent" -> pure Rent
  "transport" -> pure Transport
  "eating out" -> pure EatingOut
  "fun" -> pure Fun
  other -> complaint (show other <> " is not a category")

amountFrom :: String -> Checked Cents
amountFrom text = case String.split (Pattern ".") text of
  [ euros, cents ] | String.length cents == 2, Just e <- number euros, Just c <- number cents -> pure (Cents (e * 100 + c))
  _ -> complaint (show text <> " is not an amount like 12.50")

-- | Digits only: no sign, no blanks.
number :: String -> Maybe Int
number text = if isNumber text then Int.fromString text else Nothing

isNumber :: String -> Boolean
isNumber text = text /= "" && all isDigit (CodeUnits.toCharArray text)
  where
  isDigit c = c >= '0' && c <= '9'

------------------------------------------------------------------------------------------------
-- Summing up

type Summary = { perCategory :: Array Spent, total :: Cents, biggest :: Maybe Expense, count :: Int }

type Spent = { category :: Category, amount :: Cents }

summarise :: Array Expense -> Summary
summarise expenses =
  { perCategory: Array.sortWith (negate <<< un Cents <<< _.amount) (Array.filter (_.amount >>> notEq zero) (spentOn <$> categories))
  , total: sum (_.amount <$> expenses)
  , biggest: maximumBy (compare `on` _.amount) expenses
  , count: Array.length expenses
  }
  where
  spentOn category = { category, amount: sum (_.amount <$> Array.filter (_.category >>> eq category) expenses) }

report :: Summary -> String
report { perCategory, total, biggest, count } = String.joinWith "\n" ([ heading ] <> categoryLines <> [ totalLine ] <> biggestLine)
  where
  heading = show count <> " expenses"
  categoryLines = perCategory <#> \{ category, amount } -> column (name category) <> money amount <> share amount
  totalLine = column "total" <> money total
  biggestLine = maybe [] (pure <<< describeBiggest) biggest
  describeBiggest { date, category, amount, note } =
    column "biggest" <> money amount <> "  " <> name category <> " on " <> un Date date <> ": " <> note
  share (Cents amount) = padLeft 6 (show (amount * 100 / un Cents total) <> "%")
  column text = text <> spaces (12 - String.length text)

money :: Cents -> String
money (Cents cents) = padLeft 9 (show (cents / 100) <> "." <> twoDigits (cents `mod` 100))
  where
  twoDigits n = if n < 10 then "0" <> show n else show n

padLeft :: Int -> String -> String
padLeft width text = spaces (width - String.length text) <> text

spaces :: Int -> String
spaces n = String.joinWith "" (Array.replicate n " ")

------------------------------------------------------------------------------------------------
-- The words of the domain

newtype LineNumber = LineNumber Int

derive instance Newtype LineNumber _

newtype Date = Date String

derive instance Newtype Date _

newtype Cents = Cents Int

derive instance Newtype Cents _
derive newtype instance Eq Cents
derive newtype instance Ord Cents
derive newtype instance Semiring Cents

data Category = Groceries | Rent | Transport | EatingOut | Fun

derive instance Eq Category

categories :: Array Category
categories = [ Groceries, Rent, Transport, EatingOut, Fun ]

name :: Category -> String
name = case _ of
  Groceries -> "groceries"
  Rent -> "rent"
  Transport -> "transport"
  EatingOut -> "eating out"
  Fun -> "fun"
