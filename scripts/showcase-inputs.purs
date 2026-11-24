#!/usr/bin/env gogogo
-- | Writes what the real programs are timed on: a long file of expenses, and an order with many
-- | lines, as protobuf (protoc encodes it from its text form).
-- |
-- |   gogogo scripts/showcase-inputs.purs <directory>
module ShowcaseInputs where

import Script.Prelude

import Data.Array ((..))
import Data.String as String

main :: Effect Unit
main = run do
  given <- args # liftEffect
  case given of
    [ directory ] -> do
      mkdirp directory
      write (directory / "expenses.csv") (expenses 100000)
      write (directory / "order.txtpb") (order 100000)
      x_ "sh" [ "-c", "protoc --encode=shop.Order -I showcases/proto showcases/proto/shop.proto < " <> (directory / "order.txtpb") <> " > " <> (directory / "order.bin") ]
      log ("wrote " <> directory)
    _ -> do
      logError "usage: showcase-inputs.purs <directory>"
      exit 2 # liftEffect

expenses :: Int -> String
expenses rows = String.joinWith "\n" ([ "date,category,amount,note" ] <> (row <$> 1 .. rows)) <> "\n"
  where
  row n = String.joinWith "," [ date n, category n, amount n, "item " <> show n ]
  date n = "2026-" <> twoDigits (1 + n `mod` 12) <> "-" <> twoDigits (1 + n `mod` 28)
  category n = case n `mod` 5 of
    0 -> "groceries"
    1 -> "rent"
    2 -> "transport"
    3 -> "eating out"
    _ -> "fun"
  amount n = show (((n * 7919) `mod` 1000) `div` 100) <> "." <> twoDigits ((n * 7919) `mod` 100)

order :: Int -> String
order lines = String.joinWith "\n" ([ "id: \"A-1001\"", "customer: \"Ada\"", "coupon: \"TENOFF\"" ] <> (line <$> 1 .. lines)) <> "\n"
  where
  line n = "lines { sku: \"SKU-" <> show n <> "\" quantity: " <> show (1 + n `mod` 5) <> " unit_price_cents: " <> show (100 + (n * 37) `mod` 5000) <> " }"

twoDigits :: Int -> String
twoDigits n = if n < 10 then "0" <> show n else show n
