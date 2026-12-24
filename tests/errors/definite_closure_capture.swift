// expect-error: 4:13: variable 'x' captured by a closure before being initialized
func f() -> Int {
    var x: Int
    let g = { x + 1 }
    x = 2
    return g()
}
print(f())
