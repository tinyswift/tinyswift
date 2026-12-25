package main

import "fmt"

type Node struct {
	left, right *Node
}

func (n *Node) check() int {
	c := 1
	if n.left != nil {
		c += n.left.check()
	}
	if n.right != nil {
		c += n.right.check()
	}
	return c
}

func make_(depth int) *Node {
	if depth == 0 {
		return &Node{}
	}
	return &Node{make_(depth - 1), make_(depth - 1)}
}

func main() {
	total := 0
	for i := 0; i < 20; i++ {
		total += make_(18).check()
	}
	fmt.Println(total)
}
