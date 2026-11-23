-- | The tree is Ex.RBTree's; this one keeps old versions of it alive.
module Ex.RBTreeCk (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log, logShow)
import Ex.RBTree (Key, Tree(..), countTrue, insertNumbered)

main :: Effect Unit
main = do
  n <- inputSize 4200000
  case Array.last (makeMaps 5 n) of
    Just latest -> logShow (countTrue latest)
    Nothing -> log "fail"

-- | Ex.RBTree's tree, keeping every `freq`th version along the way, so the versions share
-- | structure.
makeMaps :: Int -> Int -> Array (Tree Key Boolean)
makeMaps freq = go Leaf []
  where
  go tree checkpoints n
    | n <= 0 = Array.snoc checkpoints tree
    | otherwise = do
        let next = insertNumbered n tree
        go next (keep n next checkpoints) (n - 1)

  keep n tree checkpoints
    | n `mod` freq == 0 = Array.snoc checkpoints tree
    | otherwise = checkpoints
