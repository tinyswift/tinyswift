// expect-error: 7:11: variable 'x' passed by reference before being initialized
func bump(_ v: inout Int) {
    v += 1
}
func f() -> Int {
    var x: Int
    bump(&x)
    return x
}
print(f())
