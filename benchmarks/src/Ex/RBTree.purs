-- | The red-black tree of Koka's rbtree benchmark (and Roc's r_b_tree_ck).
module Ex.RBTree (main, Color(..), Tree(..), Key, countTrue, insertNumber) where

import Prelude

import Bench.Input (inputSize)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  count <- inputSize 4200000
  logShow (countTrue (treeOfNumbersUpTo count))

treeOfNumbersUpTo :: Int -> Tree Key Boolean
treeOfNumbersUpTo count = insertNumbersDownFrom count Leaf
  where
  insertNumbersDownFrom number tree
    | number <= 0 = tree
    | otherwise = insertNumbersDownFrom (number - 1) (insertNumber number tree)

-- | The number as a key, marked true when it is a multiple of ten.
insertNumber :: Int -> Tree Key Boolean -> Tree Key Boolean
insertNumber number = insert (Key number) (isMultipleOfTen number)

isMultipleOfTen :: Int -> Boolean
isMultipleOfTen number = number `mod` 10 == 0

countTrue :: Tree Key Boolean -> Int
countTrue = foldTree countIfTrue 0
  where
  countIfTrue _key isTrue total = if isTrue then total + 1 else total

insert :: forall key value. Ord key => key -> value -> Tree key value -> Tree key value
insert key value tree
  | isRed tree = paintBlack (insertAndRebalance key value tree)
  | otherwise = insertAndRebalance key value tree

foldTree :: forall key value total. (key -> value -> total -> total) -> total -> Tree key value -> total
foldTree combine total = case _ of
  Leaf -> total
  Node _ left key value right -> do
    let totalWithLeft = foldTree combine total left
    foldTree combine (combine key value totalWithLeft) right

-- | Can leave a red root with a red child; `insert` paints the root black.
insertAndRebalance :: forall key value. Ord key => key -> value -> Tree key value -> Tree key value
insertAndRebalance newKey newValue = case _ of
  Leaf -> Node Red Leaf newKey newValue Leaf
  Node Red left key value right -> case compare newKey key of
    LT -> Node Red (insertInto left) key value right
    GT -> Node Red left key value (insertInto right)
    EQ -> Node Red left newKey newValue right
  Node Black left key value right -> case compare newKey key of
    LT
      | isRed left -> balanceLeft (insertInto left) key value right
      | otherwise -> Node Black (insertInto left) key value right
    GT
      | isRed right -> balanceRight left key value (insertInto right)
      | otherwise -> Node Black left key value (insertInto right)
    EQ -> Node Black left newKey newValue right
  where
  insertInto tree = insertAndRebalance newKey newValue tree

-- | A black node whose left child just became red. With a red grandchild as well, the three keys
-- | become a red node over two black ones.
balanceLeft :: forall key value. Tree key value -> key -> value -> Tree key value -> Tree key value
balanceLeft left highKey highValue aboveHigh = case left of
  Node _ (Node Red belowLow lowKey lowValue lowToMiddle) middleKey middleValue middleToHigh ->
    Node Red (Node Black belowLow lowKey lowValue lowToMiddle) middleKey middleValue (Node Black middleToHigh highKey highValue aboveHigh)
  Node _ belowLow lowKey lowValue (Node Red lowToMiddle middleKey middleValue middleToHigh) ->
    Node Red (Node Black belowLow lowKey lowValue lowToMiddle) middleKey middleValue (Node Black middleToHigh highKey highValue aboveHigh)
  Node _ belowLow lowKey lowValue lowToHigh ->
    Node Black (Node Red belowLow lowKey lowValue lowToHigh) highKey highValue aboveHigh
  Leaf -> Leaf

-- | The mirror image of `balanceLeft`.
balanceRight :: forall key value. Tree key value -> key -> value -> Tree key value -> Tree key value
balanceRight belowLow lowKey lowValue right = case right of
  Node _ (Node Red lowToMiddle middleKey middleValue middleToHigh) highKey highValue aboveHigh ->
    Node Red (Node Black belowLow lowKey lowValue lowToMiddle) middleKey middleValue (Node Black middleToHigh highKey highValue aboveHigh)
  Node _ lowToMiddle middleKey middleValue (Node Red middleToHigh highKey highValue aboveHigh) ->
    Node Red (Node Black belowLow lowKey lowValue lowToMiddle) middleKey middleValue (Node Black middleToHigh highKey highValue aboveHigh)
  Node _ lowToHigh highKey highValue aboveHigh ->
    Node Black belowLow lowKey lowValue (Node Red lowToHigh highKey highValue aboveHigh)
  Leaf -> Leaf

isRed :: forall key value. Tree key value -> Boolean
isRed = case _ of
  Node Red _ _ _ _ -> true
  Node Black _ _ _ _ -> false
  Leaf -> false

paintBlack :: forall key value. Tree key value -> Tree key value
paintBlack = case _ of
  Node _ left key value right -> Node Black left key value right
  Leaf -> Leaf

data Color = Red | Black

data Tree key value = Leaf | Node Color (Tree key value) key value (Tree key value)

newtype Key = Key Int

derive newtype instance Eq Key
derive newtype instance Ord Key
