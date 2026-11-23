module Ex.Deriv (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array ((..))
import Data.Foldable (foldM)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Effect.Console (log)

-- | Differentiates x^x again and again, printing how big each derivative is.
main :: Effect Unit
main = do
  n <- inputSize 10
  void (foldM differentiate (pow x x) (1 .. n))
  where
  x = Var (Name "x")

  differentiate f i = do
    let f' = d (Name "x") f
    log (show i <> " count: " <> show (count f'))
    pure f'

-- | The derivative with respect to `x`, simplified as it is built.
d :: Name -> Expr -> Expr
d x = case _ of
  Val _ -> Val 0
  Var y -> if x == y then Val 1 else Val 0
  Add f g -> add (d x f) (d x g)
  Mul f g -> add (mul f (d x g)) (mul g (d x f))
  Pow f g -> mul (pow f g) (add (mul (mul g (d x f)) (pow f (Val (-1)))) (mul (ln f) (d x g)))
  Ln f -> mul (d x f) (pow f (Val (-1)))

count :: Expr -> Int
count = case _ of
  Val _ -> 1
  Var _ -> 1
  Add f g -> count f + count g
  Mul f g -> count f + count g
  Pow f g -> count f + count g
  Ln f -> count f

-- | `f + g`, with the constants added up and gathered at the front.
add :: Expr -> Expr -> Expr
add = case _, _ of
  Val n, Val m -> Val (n + m)
  Val 0, f -> f
  f, Val 0 -> f
  f, Val n -> add (Val n) f
  Val n, Add (Val m) f -> add (Val (n + m)) f
  f, Add (Val n) g -> add (Val n) (add f g)
  Add f g, h -> add f (add g h)
  f, g -> Add f g

-- | `f * g`, with the constants multiplied out and gathered at the front.
mul :: Expr -> Expr -> Expr
mul = case _, _ of
  Val n, Val m -> Val (n * m)
  Val 0, _ -> Val 0
  _, Val 0 -> Val 0
  Val 1, f -> f
  f, Val 1 -> f
  f, Val n -> mul (Val n) f
  Val n, Mul (Val m) f -> mul (Val (n * m)) f
  f, Mul (Val n) g -> mul (Val n) (mul f g)
  Mul f g, h -> mul f (mul g h)
  f, g -> Mul f g

-- | `f ^ g`, worked out when both are numbers.
pow :: Expr -> Expr -> Expr
pow = case _, _ of
  Val m, Val n -> Val (power m n)
  _, Val 0 -> Val 1
  f, Val 1 -> f
  Val 0, _ -> Val 0
  f, g -> Pow f g
  where
  power a = case _ of
    0 -> 1
    1 -> a
    n -> do
      let half = power a (n `div` 2)
      half * half * (if n `mod` 2 == 0 then 1 else a)

ln :: Expr -> Expr
ln = case _ of
  Val 1 -> Val 0
  f -> Ln f

data Expr
  = Val Int
  | Var Name
  | Add Expr Expr
  | Mul Expr Expr
  | Pow Expr Expr
  | Ln Expr

newtype Name = Name String

derive instance Newtype Name _
derive newtype instance Eq Name
