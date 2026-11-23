module Bench.Summary (summary) where

import Prelude

import Data.Array as Array
import Data.Array.Indexed (Index, Indexed, at, first, index, last, withIndexed)
import Data.Maybe (Maybe, maybe)

-- | Length, first, middle and last element, and how many neighbours are out of order.
summary :: Array Int -> String
summary numbers = withIndexed numbers \indexed -> show
  [ Array.length numbers
  , valueAt indexed (first indexed)
  , valueAt indexed (index (Array.length numbers / 2) indexed)
  , valueAt indexed (last indexed)
  , outOfOrderNeighbours numbers
  ]

-- | -1 when the array has no such position.
valueAt :: forall s. Indexed s Int -> Maybe (Index s) -> Int
valueAt indexed = maybe (-1) (_ `at` indexed)

outOfOrderNeighbours :: Array Int -> Int
outOfOrderNeighbours numbers = Array.length (Array.filter identity (Array.zipWith (>) numbers (Array.drop 1 numbers)))
