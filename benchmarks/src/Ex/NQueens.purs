module Ex.NQueens (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array ((..))
import Data.Array as Array
import Data.FoldableWithIndex (allWithIndex)
import Data.Newtype (class Newtype, un)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  n <- inputSize 13
  logShow (Array.length (solutions (BoardSize n)))

-- | Every way to put a queen in each column so that no two attack each other.
solutions :: BoardSize -> Array Placement
solutions size = placeColumns (un BoardSize size)
  where
  placeColumns columns
    | columns <= 0 = [ [] ]
    | otherwise = Array.concatMap addQueen (placeColumns (columns - 1))

  addQueen placed = (_ `Array.cons` placed) <$> Array.filter (safeFrom placed) (rows size)

-- | The rows of the queens placed so far, the latest column first.
type Placement = Array Row

-- | No queen placed so far shares the row or a diagonal with this one.
safeFrom :: Placement -> Row -> Boolean
safeFrom placed queen = allWithIndex notAttacking placed
  where
  notAttacking i other = other /= queen && distance other queen /= i + 1

rows :: BoardSize -> Array Row
rows size = Row <$> (1 .. un BoardSize size)

distance :: Row -> Row -> Int
distance a b = abs (un Row a - un Row b)

newtype Row = Row Int

derive instance Newtype Row _
derive newtype instance Eq Row

newtype BoardSize = BoardSize Int

derive instance Newtype BoardSize _
