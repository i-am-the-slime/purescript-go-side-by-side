module Bench.Summary (summary) where

import Prelude

import Data.Array as Array
import Data.Array.Indexed (Index, Indexed, at, first, index, last, withIndexed)
import Data.Maybe (Maybe, maybe)

-- | Length, first, middle and last element, and how many neighbours are out of order.
summary :: Array Int -> String
summary xs = withIndexed xs \sorted -> show
  [ Array.length xs
  , valueAt sorted (first sorted)
  , valueAt sorted (index (Array.length xs / 2) sorted)
  , valueAt sorted (last sorted)
  , Array.length (Array.filter identity (Array.zipWith (>) xs (Array.drop 1 xs)))
  ]

-- | The element at a position, or -1 when the array has no such position.
valueAt :: forall s. Indexed s Int -> Maybe (Index s) -> Int
valueAt sorted = maybe (-1) (_ `at` sorted)
