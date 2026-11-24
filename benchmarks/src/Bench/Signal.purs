-- | Made-up measurements for the SIMD benchmarks: as many as the command line asks for, so that
-- | they are only known when the program runs.
module Bench.Signal (readings, otherReadings, counts) where

import Prelude

import Data.Array ((..))
import Data.Int (toNumber)

-- | Numbers between -10 and 10, in hundredths.
readings :: Int -> Array Number
readings count = map (reading 1) (1 .. count)

-- | Another set of them, scrambled differently.
otherReadings :: Int -> Array Number
otherReadings count = map (reading 7) (1 .. count)

-- | Whole numbers between 0 and 999.
counts :: Int -> Array Int
counts count = map (\position -> scrambled 3 position `mod` 1000) (1 .. count)

reading :: Int -> Int -> Number
reading seed position = toNumber (scrambled seed position `mod` 2001 - 1000) * 0.01

-- | A quadratic hash of the position, below 46337.
scrambled :: Int -> Int -> Int
scrambled seed position = do
  let wrapped = (position + seed) `mod` 46337
  ((wrapped * wrapped) `mod` 46337 * 31 + wrapped * 17) `mod` 46337
