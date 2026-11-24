package main

import (
	"fmt"

	"perceus/common"
)

const rounds = 100000

func main() {
	n := common.Arg(10000)
	signal, pattern := common.Readings(n), common.OtherReadings(n)
	total := 0.0
	for range rounds {
		total += dot(signal, pattern)
	}
	fmt.Println(total)
}

func dot(xs, ys []float64) float64 {
	total := 0.0
	for i, x := range xs {
		total += x * ys[i]
	}
	return total
}
