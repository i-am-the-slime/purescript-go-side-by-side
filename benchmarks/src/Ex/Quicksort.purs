-- | Roc's Quicksort.roc: Lomuto partitioning, in place. Roc mutates its `List` in place because
-- | the list is unique; in PureScript that local mutation is spelled with `ST`.
module Ex.Quicksort (main, sortBy) where

import Prelude

import Bench.Input (inputSize)
import Bench.QuicksortInput (generated, rocInput)
import Bench.Summary (summary)
import Control.Monad.ST (ST)
import Data.Array.Indexed (Index)
import Data.Array.ST.Indexed (Fixed, first, last, next, prev, read, swap, withArray)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  count <- inputSize 1
  log case count of
    1 -> show (sortBy compare rocInput)
    _ -> summary (sortBy compare (generated count))

-- | Sorts a copy of the array in place.
sortBy :: forall item. (item -> item -> Ordering) -> Array item -> Array item
sortBy order unsorted = withArray sortAll unsorted
  where
  sortAll :: forall s h. Fixed s h item -> ST h Unit
  sortAll items = case first items, last items of
    Just low, Just high -> quicksort low high items
    _, _ -> pure unit

  quicksort :: forall s h. Index s -> Index s -> Fixed s h item -> ST h Unit
  quicksort low high items = when (low < high) do
    pivotIndex <- partition low high items
    for_ (prev pivotIndex items) \beforePivot -> quicksort low beforePivot items
    for_ (next pivotIndex items) \afterPivot -> quicksort afterPivot high items

  -- Moves everything up to the pivot (the item at `high`) in front of it, and says where it ends
  -- up.
  partition :: forall s h. Index s -> Index s -> Fixed s h item -> ST h (Index s)
  partition low high items = do
    pivot <- read high items
    pivotIndex <- scan pivot low low
    swap pivotIndex high items
    pure pivotIndex
    where
    scan pivot boundary position = do
      item <- read position items
      newBoundary <- if goesBefore pivot item then moveInFront boundary position else pure boundary
      case next position items of
        Just nextPosition | nextPosition < high -> scan pivot newBoundary nextPosition
        _ -> pure newBoundary

    -- The boundary is never past `position`, so there is always a place after it.
    moveInFront boundary position = do
      swap boundary position items
      pure (fromMaybe high (next boundary items))

  goesBefore pivot item = order item pivot /= GT
