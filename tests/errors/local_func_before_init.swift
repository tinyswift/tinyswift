// expect-error: 5:5: constant 'x' captured by a local function before being initialized
func f() {
    let x: Int
    func show() { print(x) }
    show()
    x = 1
}
f()
