-- | How far apart the highest and the lowest of a list of counts are, once for every round.
module Ex.HighestAndLowest (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.Signal (counts)
import Data.Array ((..))
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  count <- inputSize 10000
  let visitors = counts count
  logShow (foldl (\total _ -> total + spread visitors) 0 (1 .. rounds))

-- | The highest count minus the lowest.
spread :: Array Int -> Int
spread numbers = highest - lowest
  where
  highest = foldl max bottom numbers
  lowest = foldl min top numbers

rounds :: Int
rounds = 100000
