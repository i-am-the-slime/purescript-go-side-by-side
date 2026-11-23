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
  n <- inputSize 1
  log case n of
    1 -> show (sortBy compare rocInput)
    _ -> summary (sortBy compare (generated n))

-- | Sorts a copy of the array in place.
sortBy :: forall a. (a -> a -> Ordering) -> Array a -> Array a
sortBy order xs = withArray sortAll xs
  where
  sortAll :: forall s h. Fixed s h a -> ST h Unit
  sortAll arr = case first arr, last arr of
    Just low, Just high -> quicksort low high arr
    _, _ -> pure unit

  quicksort :: forall s h. Index s -> Index s -> Fixed s h a -> ST h Unit
  quicksort low high arr = when (low < high) do
    pivotIndex <- partition low high arr
    for_ (prev pivotIndex arr) \left -> quicksort low left arr
    for_ (next pivotIndex arr) \right -> quicksort right high arr

  -- Moves everything up to the pivot (the element at `high`) in front of it, and says where it
  -- ends up.
  partition :: forall s h. Index s -> Index s -> Fixed s h a -> ST h (Index s)
  partition low high arr = do
    pivot <- read high arr
    pivotIndex <- scan pivot low low
    swap pivotIndex high arr
    pure pivotIndex
    where
    scan pivot boundary i = do
      value <- read i arr
      boundary' <- if order value pivot /= GT then moveLeft boundary i else pure boundary
      case next i arr of
        Just i' | i' < high -> scan pivot boundary' i'
        _ -> pure boundary'

    -- The boundary is never past `i`, so there is always a place after it.
    moveLeft boundary i = do
      swap boundary i arr
      pure (fromMaybe high (next boundary arr))
