module Ex.NQueens (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array ((..))
import Data.Array as Array
import Data.FoldableWithIndex (allWithIndex)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  size <- inputSize 13
  logShow (Array.length (solutions (BoardSize size)))

-- | Every way to put a queen in each column so that no two attack each other.
solutions :: BoardSize -> Array Placement
solutions size = placeQueensIn (columnCount size)
  where
  placeQueensIn columns
    | columns <= 0 = [ noQueens ]
    | otherwise = Array.concatMap addQueen (placeQueensIn (columns - 1))

  addQueen placed = withQueenOnTop placed <$> Array.filter (isSafeFrom placed) (rows size)

  noQueens = []

  withQueenOnTop placed row = Array.cons row placed

-- | The rows of the queens placed so far, the latest column first.
type Placement = Array Row

isSafeFrom :: Placement -> Row -> Boolean
isSafeFrom placed newQueen = allWithIndex leavesNewQueenAlone placed
  where
  leavesNewQueenAlone index queen = leavesAlone queen newQueen (columnsApart index)

  columnsApart index = index + 1

leavesAlone :: Row -> Row -> Int -> Boolean
leavesAlone = not attacks

attacks :: Row -> Row -> Int -> Boolean
attacks queen otherQueen columnsApart = queen == otherQueen || sameDiagonal queen otherQueen columnsApart

sameDiagonal :: Row -> Row -> Int -> Boolean
sameDiagonal (Row row) (Row otherRow) columnsApart = abs (row - otherRow) == columnsApart

rows :: BoardSize -> Array Row
rows (BoardSize size) = Row <$> (1 .. size)

columnCount :: BoardSize -> Int
columnCount (BoardSize size) = size

newtype Row = Row Int

derive newtype instance Eq Row

newtype BoardSize = BoardSize Int
