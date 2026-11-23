-- | The tree is Ex.RBTree's; this one keeps old versions of it alive.
module Ex.RBTreeCk (main) where

import Prelude

import Bench.Input (inputSize)
import Data.List (List(..), (:))
import Effect (Effect)
import Effect.Console (log, logShow)
import Ex.RBTree (Tree(..), countTrue, insert)

main :: Effect Unit
main = do
  n <- inputSize 4200000
  case makeMaps 5 n of
    latest : _ -> logShow (countTrue latest)
    Nil -> log "fail"

-- | Every `freq`th tree along the way is kept, so the trees share structure.
makeMaps :: Int -> Int -> List (Tree Int Boolean)
makeMaps freq = go Leaf Nil
  where
  go tree checkpoints n
    | n <= 0 = tree : checkpoints
    | otherwise = do
        let next = insert n (n `mod` 10 == 0) tree
        go next (if n `mod` freq == 0 then next : checkpoints else checkpoints) (n - 1)
