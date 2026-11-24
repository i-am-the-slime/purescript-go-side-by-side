package main

import (
	"fmt"
	"math"

	"perceus/common"
)

const rounds = 100000

func main() {
	visitors := common.Counts(common.Arg(10000))
	total := 0
	for range rounds {
		total += spread(visitors)
	}
	fmt.Println(total)
}

// spread is the highest count minus the lowest.
func spread(xs []int) int {
	highest, lowest := math.MinInt, math.MaxInt
	for _, x := range xs {
		highest = max(highest, x)
		lowest = min(lowest, x)
	}
	return highest - lowest
}
