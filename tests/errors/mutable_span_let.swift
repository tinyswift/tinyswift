// expect-error: 5:5: cannot assign to value: 'view' is a 'let' constant
func f() {
    var xs = [1]
    let view = xs.mutableSpan
    view[0] = 2
}
f()
