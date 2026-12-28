// expect-error: 4:40: raw spans of 'String' values are not supported yet
func f() {
    let xs = [1, 2]
    print(xs.span.bytes.unsafeLoad(as: String.self))
}
f()
