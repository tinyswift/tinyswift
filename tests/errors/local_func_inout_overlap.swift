// expect-error: 5:9: overlapping accesses to 'x'
func f() {
    var x = 1
    func add(_ y: inout Int) { y += x }
    add(&x)
}
f()
