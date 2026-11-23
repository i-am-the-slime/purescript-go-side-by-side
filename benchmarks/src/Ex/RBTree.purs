-- | The red-black tree of Koka's rbtree benchmark (and Roc's r_b_tree_ck).
module Ex.RBTree (main, Color(..), Tree(..), Key(..), insert, foldTree, countTrue, insertNumbered) where

import Prelude

import Bench.Input (inputSize)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  n <- inputSize 4200000
  logShow (countTrue (makeTree n))

-- | The keys from `n` down to 1, every tenth one true.
makeTree :: Int -> Tree Key Boolean
makeTree = go Leaf
  where
  go tree n
    | n <= 0 = tree
    | otherwise = go (insertNumbered n tree) (n - 1)

-- | Puts in the key `n`, true when it is a multiple of ten.
insertNumbered :: Int -> Tree Key Boolean -> Tree Key Boolean
insertNumbered n = insert (Key n) (n `mod` 10 == 0)

countTrue :: Tree Key Boolean -> Int
countTrue = foldTree count 0
  where
  count _ value total = if value then total + 1 else total

insert :: forall k v. Ord k => k -> v -> Tree k v -> Tree k v
insert k v tree
  | isRed tree = setBlack (ins k v tree)
  | otherwise = ins k v tree

foldTree :: forall k v b. (k -> v -> b -> b) -> b -> Tree k v -> b
foldTree f acc = case _ of
  Leaf -> acc
  Node _ l k v r -> foldTree f (f k v (foldTree f acc l)) r

ins :: forall k v. Ord k => k -> v -> Tree k v -> Tree k v
ins kx vx = case _ of
  Leaf -> Node Red Leaf kx vx Leaf
  Node Red a ky vy b -> case compare kx ky of
    LT -> Node Red (ins kx vx a) ky vy b
    GT -> Node Red a ky vy (ins kx vx b)
    EQ -> Node Red a kx vx b
  Node Black a ky vy b -> case compare kx ky of
    LT
      | isRed a -> balanceLeft (ins kx vx a) ky vy b
      | otherwise -> Node Black (ins kx vx a) ky vy b
    GT
      | isRed b -> balanceRight a ky vy (ins kx vx b)
      | otherwise -> Node Black a ky vy (ins kx vx b)
    EQ -> Node Black a kx vx b

-- | Rebalances a black node whose left child just became a red node.
balanceLeft :: forall k v. Tree k v -> k -> v -> Tree k v -> Tree k v
balanceLeft left kv vv right = case left of
  Node _ (Node Red l kx vx r1) ky vy r2 -> Node Red (Node Black l kx vx r1) ky vy (Node Black r2 kv vv right)
  Node _ l1 ky vy (Node Red l2 kx vx r) -> Node Red (Node Black l1 ky vy l2) kx vx (Node Black r kv vv right)
  Node _ l ky vy r -> Node Black (Node Red l ky vy r) kv vv right
  Leaf -> Leaf

-- | Rebalances a black node whose right child just became a red node.
balanceRight :: forall k v. Tree k v -> k -> v -> Tree k v -> Tree k v
balanceRight left kv vv right = case right of
  Node _ (Node Red l kx1 vx1 r1) ky vy r2 -> Node Red (Node Black left kv vv l) kx1 vx1 (Node Black r1 ky vy r2)
  Node _ l1 ky vy (Node Red l2 kx2 vx2 r2) -> Node Red (Node Black left kv vv l1) ky vy (Node Black l2 kx2 vx2 r2)
  Node _ l ky vy r -> Node Black left kv vv (Node Red l ky vy r)
  Leaf -> Leaf

isRed :: forall k v. Tree k v -> Boolean
isRed = case _ of
  Node Red _ _ _ _ -> true
  Node Black _ _ _ _ -> false
  Leaf -> false

setBlack :: forall k v. Tree k v -> Tree k v
setBlack = case _ of
  Node _ l k v r -> Node Black l k v r
  Leaf -> Leaf

data Color = Red | Black

data Tree k v = Leaf | Node Color (Tree k v) k v (Tree k v)

newtype Key = Key Int

derive instance Newtype Key _
derive newtype instance Eq Key
derive newtype instance Ord Key
