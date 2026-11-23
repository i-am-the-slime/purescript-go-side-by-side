module Ex.Deriv (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array ((..))
import Data.Foldable (foldM)
import Effect (Effect)
import Effect.Console (log)

-- | Differentiates x^x again and again, printing how big each derivative is.
main :: Effect Unit
main = do
  times <- inputSize 10
  void (foldM differentiateAndReport (pow x x) (1 .. times))
  where
  x = Var (Name "x")

  differentiateAndReport expression step = do
    let next = derivative (Name "x") expression
    log (show step <> " count: " <> show (leafCount next))
    pure next

-- | Simplified as it is built.
derivative :: Name -> Expr -> Expr
derivative variable = case _ of
  Val _ -> Val 0
  Var name -> if variable == name then Val 1 else Val 0
  Add left right -> add (derivativeOf left) (derivativeOf right)
  Mul left right -> productRule left right
  Pow base exponent -> powerRule base exponent
  Ln inner -> mul (derivativeOf inner) (reciprocal inner)
  where
  derivativeOf expression = derivative variable expression

  productRule left right = add (mul left (derivativeOf right)) (mul right (derivativeOf left))

  -- (f ^ g)' = f ^ g * (g * f' * f ^ -1 + ln f * g')
  powerRule base exponent =
    mul (pow base exponent) (add (mul (mul exponent (derivativeOf base)) (reciprocal base)) (mul (ln base) (derivativeOf exponent)))

leafCount :: Expr -> Int
leafCount = case _ of
  Val _ -> 1
  Var _ -> 1
  Add left right -> leafCount left + leafCount right
  Mul left right -> leafCount left + leafCount right
  Pow base exponent -> leafCount base + leafCount exponent
  Ln inner -> leafCount inner

-- | With the constants added up and gathered at the front.
add :: Expr -> Expr -> Expr
add = case _, _ of
  Val left, Val right -> Val (left + right)
  Val 0, right -> right
  left, Val 0 -> left
  left, Val constant -> add (Val constant) left
  Val constant, Add (Val other) rest -> add (Val (constant + other)) rest
  left, Add (Val constant) rest -> add (Val constant) (add left rest)
  Add first second, right -> add first (add second right)
  left, right -> Add left right

-- | With the constants multiplied out and gathered at the front.
mul :: Expr -> Expr -> Expr
mul = case _, _ of
  Val left, Val right -> Val (left * right)
  Val 0, _ -> Val 0
  _, Val 0 -> Val 0
  Val 1, right -> right
  left, Val 1 -> left
  left, Val constant -> mul (Val constant) left
  Val constant, Mul (Val other) rest -> mul (Val (constant * other)) rest
  left, Mul (Val constant) rest -> mul (Val constant) (mul left rest)
  Mul first second, right -> mul first (mul second right)
  left, right -> Mul left right

-- | Worked out when both are numbers.
pow :: Expr -> Expr -> Expr
pow = case _, _ of
  Val base, Val exponent -> Val (power base exponent)
  _, Val 0 -> Val 1
  base, Val 1 -> base
  Val 0, _ -> Val 0
  base, exponent -> Pow base exponent

ln :: Expr -> Expr
ln = case _ of
  Val 1 -> Val 0
  inner -> Ln inner

reciprocal :: Expr -> Expr
reciprocal expression = pow expression (Val (-1))

power :: Int -> Int -> Int
power base = case _ of
  0 -> 1
  1 -> base
  exponent -> do
    let half = power base (exponent `div` 2)
    half * half * (if isEven exponent then 1 else base)

isEven :: Int -> Boolean
isEven number = number `mod` 2 == 0

data Expr
  = Val Int
  | Var Name
  | Add Expr Expr
  | Mul Expr Expr
  | Pow Expr Expr
  | Ln Expr

newtype Name = Name String

derive newtype instance Eq Name
