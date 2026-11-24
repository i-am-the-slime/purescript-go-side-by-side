package common

// Readings are numbers between -10 and 10, in hundredths.
func Readings(count int) []float64 { return readings(1, count) }

// OtherReadings are another set of them, scrambled differently.
func OtherReadings(count int) []float64 { return readings(7, count) }

// Counts are whole numbers between 0 and 999.
func Counts(count int) []int {
	counts := make([]int, count)
	for i := range counts {
		counts[i] = scrambled(3, i+1) % 1000
	}
	return counts
}

func readings(seed, count int) []float64 {
	readings := make([]float64, count)
	for i := range readings {
		readings[i] = float64(scrambled(seed, i+1)%2001-1000) * 0.01
	}
	return readings
}

// scrambled is a quadratic hash of the position, below 46337.
func scrambled(seed, position int) int {
	wrapped := (position + seed) % 46337
	return (wrapped*wrapped%46337*31 + wrapped*17) % 46337
}
