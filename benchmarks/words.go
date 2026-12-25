package main

import (
	"fmt"
	"strconv"
)

func main() {
	vocabulary := []string{"alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta", "iota", "kappa"}
	seed := 42
	counts := map[string]int{}
	for i := 0; i < 2000000; i++ {
		seed = (seed*1103515245 + 12345) & 0x7fffffff
		word := vocabulary[seed%len(vocabulary)] + strconv.Itoa(seed%100)
		counts[word]++
	}
	best, bestCount := "", 0
	for word, n := range counts {
		if n > bestCount || n == bestCount && word < best {
			best, bestCount = word, n
		}
	}
	fmt.Println(len(counts), best, bestCount)
}
