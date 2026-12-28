package main

import (
	"cmp"
	"fmt"
	"slices"
)

type Record struct{ key, value int }

var seed = 42

func random() int {
	seed = (seed*1103515245 + 12345) & 0x7fffffff
	return seed
}

func main() {
	var records []Record
	for i := 0; i < 3000000; i++ {
		records = append(records, Record{random() / 1000, i})
	}
	slices.SortFunc(records, func(a, b Record) int {
		if a.key != b.key {
			return cmp.Compare(a.key, b.key)
		}
		return cmp.Compare(a.value, b.value)
	})
	hash := 0
	for i, r := range records {
		hash = (hash*31 + (r.value ^ i)) & 0xffffffff
	}
	fmt.Println(records[0].key, records[len(records)-1].key, hash)
}
