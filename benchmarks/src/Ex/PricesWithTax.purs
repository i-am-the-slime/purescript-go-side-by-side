-- | What a basket of prices comes to with tax, for a tax rate that changes every round.
module Ex.PricesWithTax (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.Signal (readings)
import Data.Array ((..))
import Data.Foldable (foldl, sum)
import Data.Int (toNumber)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  count <- inputSize 10000
  let prices = map priceFrom (readings count)
  logShow (foldl (\total round -> total + totalWithTax (taxRate round) prices) 0.0 (1 .. rounds))

totalWithTax :: Number -> Array Number -> Number
totalWithTax rate prices = sum (map withTax prices)
  where
  withTax price = price * (1.0 + rate)

-- | Somewhere between 0 and 19 percent.
taxRate :: Int -> Number
taxRate round = toNumber (round `mod` 20) * 0.01

-- | Readings run from -10 to 10; prices from 1 to 21.
priceFrom :: Number -> Number
priceFrom reading = reading + 11.0

rounds :: Int
rounds = 100000
