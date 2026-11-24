-- | Multiplies two signals element by element and adds up the products, once for every round.
module Ex.DotProduct (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.Signal (otherReadings, readings)
import Data.Array ((..), zipWith)
import Data.Foldable (foldl, sum)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  count <- inputSize 10000
  let signal = readings count
  let pattern = otherReadings count
  logShow (foldl (\total _ -> total + dot signal pattern) 0.0 (1 .. rounds))

dot :: Array Number -> Array Number -> Number
dot left right = sum (zipWith (*) left right)

rounds :: Int
rounds = 100000
