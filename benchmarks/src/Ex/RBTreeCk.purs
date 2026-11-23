-- | The tree is Ex.RBTree's; this one keeps old versions of it alive.
module Ex.RBTreeCk (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log, logShow)
import Ex.RBTree (Key, Tree(..), countTrue, insertNumber)

main :: Effect Unit
main = do
  count <- inputSize 4200000
  case Array.last (keptVersions 5 count) of
    Just latest -> logShow (countTrue latest)
    Nothing -> log "fail"

-- | Ex.RBTree's tree, keeping every `interval`th version along the way, so the versions share
-- | structure.
keptVersions :: Int -> Int -> Array (Tree Key Boolean)
keptVersions interval count = insertNumbersDownFrom count Leaf []
  where
  insertNumbersDownFrom number tree kept
    | number <= 0 = Array.snoc kept tree
    | otherwise = do
        let nextTree = insertNumber number tree
        insertNumbersDownFrom (number - 1) nextTree (keepAt number nextTree kept)

  keepAt number tree kept
    | isCheckpoint number = Array.snoc kept tree
    | otherwise = kept

  isCheckpoint number = number `mod` interval == 0
