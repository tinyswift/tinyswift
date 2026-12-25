package main

import "fmt"

func main() {
	limit := 20000000
	composite := make([]bool, limit+1)
	count := 0
	for i := 2; i <= limit; i++ {
		if !composite[i] {
			count++
			for j := i * i; j <= limit; j += i {
				composite[j] = true
			}
		}
	}
	fmt.Println(count)
}
