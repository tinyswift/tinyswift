// expect-error: 5:24: 'break' cannot transfer control out of a defer statement
func f() {
    for i in 0..<3 {
        defer {
            if i > 0 { break }
        }
    }
}
