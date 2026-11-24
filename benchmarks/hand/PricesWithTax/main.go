package main

import (
	"fmt"

	"perceus/common"
)

const rounds = 100000

func main() {
	prices := common.Readings(common.Arg(10000))
	for i := range prices {
		prices[i] += 11 // readings run from -10 to 10; prices from 1 to 21
	}
	total := 0.0
	for round := 1; round <= rounds; round++ {
		total += totalWithTax(float64(round%20)*0.01, prices)
	}
	fmt.Println(total)
}

func totalWithTax(rate float64, prices []float64) float64 {
	withTax := 1 + rate
	total := 0.0
	for _, price := range prices {
		total += price * withTax
	}
	return total
}
