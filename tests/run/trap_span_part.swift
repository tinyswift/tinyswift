// expect-trap: Fatal error: Index out of range
func f() {
    let xs = [1, 2, 3]
    let part = xs.span.extracting(first: 2)
    print(part[1])
    print(part[2])
}
f()
