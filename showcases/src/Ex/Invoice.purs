module Ex.Invoice (main) where

import Prelude

import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Foldable (for_, sum)
import Effect (Effect)
import Effect.Console (error)
import Go.Bytes as Go
import Go.Error (GoError)
import Go.OS (ExitCode(..), exit)
import Go.OS.Stdio (readAllBytes, writeStdoutBytes)
import Yoga.Protobuf.Bytes (Bytes)
import Yoga.Protobuf.Error (DecodeError)
import Yoga.Protobuf.Generated.Shop (Invoice, InvoiceLine, Line, Order, decodeOrder, encodeInvoice)

-- | Reads an order, checks it and writes its invoice: protobuf in, protobuf out.
main :: Effect Unit
main = do
  input <- readAllBytes
  either complainAndExit (void <<< writeStdoutBytes) (invoiceFor =<< lmap CouldNotRead input)

invoiceFor :: Go.Bytes -> Either Rejection Go.Bytes
invoiceFor bytes = do
  order <- decodeOrder (fromGo bytes) # lmap Undecodable
  checkCustomerAndLines order
  discount <- discountFor order.coupon (subtotalOf order)
  pure (toGo (encodeInvoice (invoice order discount)))

data Rejection
  = CouldNotRead GoError
  | Undecodable DecodeError
  | NoCustomer
  | NoLines
  | NoQuantity String
  | UnknownCoupon String

complainAndExit :: Rejection -> Effect Unit
complainAndExit rejection = do
  error (complaint rejection)
  exit (ExitCode 1)
  where
  complaint = case _ of
    CouldNotRead reason -> "can't read the order: " <> show reason
    Undecodable reason -> "that's not an order: " <> show reason
    NoCustomer -> "the order has no customer"
    NoLines -> "the order has nothing on it"
    NoQuantity sku -> sku <> " has no quantity"
    UnknownCoupon coupon -> coupon <> " is not a coupon"

checkCustomerAndLines :: Order -> Either Rejection Unit
checkCustomerAndLines { customer, lines } = do
  when (customer == "") (Left NoCustomer)
  when (Array.null lines) (Left NoLines)
  for_ lines \{ sku, quantity } -> when (quantity <= 0) (Left (NoQuantity sku))

-- | Ten percent off with TENOFF, nothing off without a coupon.
discountFor :: String -> Cents -> Either Rejection Cents
discountFor coupon subtotal = case coupon of
  "" -> Right 0
  "TENOFF" -> Right (subtotal / 10)
  unknown -> Left (UnknownCoupon unknown)

invoice :: Order -> Cents -> Invoice
invoice order discount =
  { orderId: order.id
  , customer: order.customer
  , lines: invoiceLine <$> order.lines
  , subtotalCents: subtotalOf order
  , discountCents: discount
  , totalCents: subtotalOf order - discount
  }

invoiceLine :: Line -> InvoiceLine
invoiceLine { sku, quantity, unitPriceCents } = { sku, quantity, cents: quantity * unitPriceCents }

subtotalOf :: Order -> Cents
subtotalOf order = sum (_.cents <<< invoiceLine <$> order.lines)

type Cents = Int

-- | Go's bytes and protobuf's are both a []byte.
foreign import fromGo :: Go.Bytes -> Bytes
foreign import toGo :: Bytes -> Go.Bytes
