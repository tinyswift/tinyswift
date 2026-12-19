// flags: --no-alloc
// expect-error: 5:12: a closure that captures variables allocates memory
func counter() -> () -> Int {
    var n = 0
    return { n += 1; return n }
}
