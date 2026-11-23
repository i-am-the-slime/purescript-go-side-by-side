module Ex.CFold (main) where

import Prelude

import Bench.Input (inputSize)
import Effect (Effect)
import Effect.Console (log)

-- | Builds a big sum, then shows it is worth the same after reassociating it and folding its
-- | constants.
main :: Effect Unit
main = do
  depth <- inputSize 20
  let expression = sumTree (Depth depth) 1
  log (show (eval expression) <> " & " <> show (eval (constFolding (reassoc expression))))

-- | A full tree of sums, with the numbers at its leaves counting up and down from `number`.
sumTree :: Depth -> Int -> Expr
sumTree depth number
  | isBottom depth = leaf number
  | otherwise = Add (sumTree below (number + 1)) (sumTree below (max (number - 1) 0))
  where
  below = oneLevelDown depth

-- | A zero becomes a variable, so that not everything folds away.
leaf :: Int -> Expr
leaf number = if number == 0 then Var 1 else Val number

eval :: Expr -> Int
eval = case _ of
  Var _ -> 0
  Val number -> number
  Add left right -> eval left + eval right
  Mul left right -> eval left * eval right

-- | Turns every chain of sums (and of products) into one that leans right.
reassoc :: Expr -> Expr
reassoc = case _ of
  Add left right -> rightLeaningSum (reassoc left) (reassoc right)
  Mul left right -> rightLeaningProduct (reassoc left) (reassoc right)
  expression -> expression
  where
  rightLeaningSum left right = case left of
    Add first rest -> Add first (rightLeaningSum rest right)
    _ -> Add left right

  rightLeaningProduct left right = case left of
    Mul first rest -> Mul first (rightLeaningProduct rest right)
    _ -> Mul left right

-- | Adds up (and multiplies out) the numbers that end up next to each other.
constFolding :: Expr -> Expr
constFolding = case _ of
  Add left right -> addConstants (constFolding left) (constFolding right)
  Mul left right -> multiplyConstants (constFolding left) (constFolding right)
  expression -> expression
  where
  addConstants = case _, _ of
    Val left, Val right -> Val (left + right)
    Val left, Add (Val right) rest -> Add (Val (left + right)) rest
    Val left, Add rest (Val right) -> Add (Val (left + right)) rest
    left, right -> Add left right

  multiplyConstants = case _, _ of
    Val left, Val right -> Val (left * right)
    Val left, Mul (Val right) rest -> Mul (Val (left * right)) rest
    Val left, Mul rest (Val right) -> Mul (Val (left * right)) rest
    left, right -> Mul left right

data Expr
  = Add Expr Expr
  | Mul Expr Expr
  | Val Int
  | Var Int

newtype Depth = Depth Int

isBottom :: Depth -> Boolean
isBottom (Depth levels) = levels == 0

oneLevelDown :: Depth -> Depth
oneLevelDown (Depth levels) = Depth (levels - 1)
