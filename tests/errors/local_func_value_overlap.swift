// expect-error: 7:12: overlapping accesses to 'x'
func modify(_ a: inout Int, _ f: () -> Void) { a += 1; f() }
func f() {
    var x = 1
    func deep() { x += 1 }
    func show() { deep() }
    modify(&x, show)
}
f()
