package main

import (
	"fmt"

	"perceus/common"
)

const rounds = 100000

func main() {
	temperatures := common.Readings(common.Arg(10000))
	total := 0.0
	for range rounds {
		total += sum(temperatures)
	}
	fmt.Println(total)
}

func sum(xs []float64) float64 {
	total := 0.0
	for _, x := range xs {
		total += x
	}
	return total
}
