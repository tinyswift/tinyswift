// expect-error: 4:16: cannot pass immutable value: 'xs' is a 'let' constant
func f() {
    let xs = [1]
    var view = xs.mutableSpan
    view[0] = 2
}
f()
