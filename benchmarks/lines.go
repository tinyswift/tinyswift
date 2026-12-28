package main

import (
	"bufio"
	"fmt"
	"os"
	"sort"
	"strconv"
	"strings"
)

func main() {
	totals := map[string]int{}
	skipped := 0
	input := bufio.NewScanner(os.Stdin)
	for input.Scan() {
		fields := strings.Split(input.Text(), " ")
		if len(fields) == 4 {
			if bytes, err := strconv.Atoi(fields[3]); err == nil {
				totals[fields[1]] += bytes
				continue
			}
		}
		skipped++
	}
	paths := make([]string, 0, len(totals))
	for path := range totals {
		paths = append(paths, path)
	}
	sort.Slice(paths, func(i, j int) bool {
		a, b := paths[i], paths[j]
		if totals[a] != totals[b] {
			return totals[a] > totals[b]
		}
		return a < b
	})
	for _, path := range paths[:min(5, len(paths))] {
		fmt.Println(path, totals[path])
	}
	fmt.Println(len(totals), skipped)
}
