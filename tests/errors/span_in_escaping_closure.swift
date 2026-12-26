// expect-error: 5:16: an escaping closure cannot capture the span 'view'
func f() {
    let xs = [1]
    let view = xs.span
    let show = { print(view[0]) }
    show()
}
f()
