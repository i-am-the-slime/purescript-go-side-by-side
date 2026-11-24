-- | Adds up a day of sensor readings, once for every round.
module Ex.SumReadings (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.Signal (readings)
import Data.Array ((..))
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  count <- inputSize 10000
  let temperatures = readings count
  logShow (foldl (\total _ -> total + sumOf temperatures) 0.0 (1 .. rounds))

sumOf :: Array Number -> Number
sumOf = foldl (+) 0.0

rounds :: Int
rounds = 100000
