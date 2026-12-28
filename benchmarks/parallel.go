package main

import "fmt"

func isPrime(n int) bool {
	if n < 2 {
		return false
	}
	for d := 2; d*d <= n; d++ {
		if n%d == 0 {
			return false
		}
	}
	return true
}

func countPrimes(start, end int) int {
	count := 0
	for n := start; n < end; n++ {
		if isPrime(n) {
			count++
		}
	}
	return count
}

func main() {
	const tasks = 64
	const size = 6000000 / tasks
	results := make(chan int)
	for i := 0; i < tasks; i++ {
		go func() { results <- countPrimes(i*size, (i+1)*size) }()
	}
	sum := 0
	for i := 0; i < tasks; i++ {
		sum += <-results
	}
	fmt.Println(sum)
}
