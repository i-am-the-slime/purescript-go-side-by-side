package main

import (
	"fmt"

	"perceus/common"
)

// countSolutions counts the ways to fill the columns from column on, with queens[:column]
// already placed, backtracking in one slice.
func countSolutions(queens []int, column int) int {
	if column == len(queens) {
		return 1
	}
	count := 0
	for row := 1; row <= len(queens); row++ {
		if safe(queens[:column], row) {
			queens[column] = row
			count += countSolutions(queens, column+1)
		}
	}
	return count
}

// safe reports whether a queen in this row of the next column is attacked by none of placed.
func safe(placed []int, row int) bool {
	for i, q := range placed {
		apart := len(placed) - i
		if q == row || q == row+apart || q == row-apart {
			return false
		}
	}
	return true
}

func main() {
	n := common.Arg(13)
	fmt.Println(countSolutions(make([]int, n), 0))
}
