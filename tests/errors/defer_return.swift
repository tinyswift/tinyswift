// expect-error: 4:9: 'return' cannot transfer control out of a defer statement
func f() -> Int {
    defer {
        return
    }
    return 1
}
