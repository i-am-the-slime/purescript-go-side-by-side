package main

import (
	"errors"
	"fmt"
	"io"
	"os"

	"google.golang.org/protobuf/proto"

	"showcases.local/hand/Invoice/shoppb"
)

// Reads an order, checks it and writes its invoice: protobuf in, protobuf out.
func main() {
	order, err := io.ReadAll(os.Stdin)
	if err != nil {
		fail("can't read the order: %v", err)
	}
	invoice, err := invoiceFor(order)
	if err != nil {
		fail("%v", err)
	}
	os.Stdout.Write(invoice)
}

func invoiceFor(data []byte) ([]byte, error) {
	var order shoppb.Order
	if err := proto.Unmarshal(data, &order); err != nil {
		return nil, fmt.Errorf("that's not an order: %w", err)
	}
	if err := checkCustomerAndLines(&order); err != nil {
		return nil, err
	}
	subtotal := subtotalOf(&order)
	discount, err := discountFor(order.GetCoupon(), subtotal)
	if err != nil {
		return nil, err
	}
	return proto.Marshal(invoice(&order, subtotal, discount))
}

func checkCustomerAndLines(order *shoppb.Order) error {
	if order.GetCustomer() == "" {
		return errors.New("the order has no customer")
	}
	if len(order.GetLines()) == 0 {
		return errors.New("the order has nothing on it")
	}
	for _, line := range order.GetLines() {
		if line.GetQuantity() <= 0 {
			return fmt.Errorf("%s has no quantity", line.GetSku())
		}
	}
	return nil
}

// discountFor gives ten percent off with TENOFF, nothing off without a coupon.
func discountFor(coupon string, subtotal int32) (int32, error) {
	switch coupon {
	case "":
		return 0, nil
	case "TENOFF":
		return subtotal / 10, nil
	default:
		return 0, fmt.Errorf("%s is not a coupon", coupon)
	}
}

func invoice(order *shoppb.Order, subtotal, discount int32) *shoppb.Invoice {
	lines := make([]*shoppb.InvoiceLine, len(order.GetLines()))
	for i, line := range order.GetLines() {
		lines[i] = invoiceLine(line)
	}
	return &shoppb.Invoice{
		OrderId:       order.GetId(),
		Customer:      order.GetCustomer(),
		Lines:         lines,
		SubtotalCents: subtotal,
		DiscountCents: discount,
		TotalCents:    subtotal - discount,
	}
}

func invoiceLine(line *shoppb.Line) *shoppb.InvoiceLine {
	return &shoppb.InvoiceLine{Sku: line.GetSku(), Quantity: line.GetQuantity(), Cents: line.GetQuantity() * line.GetUnitPriceCents()}
}

func subtotalOf(order *shoppb.Order) int32 {
	var subtotal int32
	for _, line := range order.GetLines() {
		subtotal += line.GetQuantity() * line.GetUnitPriceCents()
	}
	return subtotal
}

func fail(format string, args ...any) {
	fmt.Fprintf(os.Stderr, format+"\n", args...)
	os.Exit(1)
}
