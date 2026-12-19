func f() -> Int {
    let base = 5
    func g() -> Int {
        return base + 1
    }
    return g()
}
// expect-error: 4:16: nested functions cannot capture local variable 'base' yet
