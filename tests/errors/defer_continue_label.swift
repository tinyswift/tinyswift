// expect-error: 6:28: 'continue' cannot transfer control out of a defer statement
func f() {
    outer: for i in 0..<3 {
        defer {
            for j in 0..<i {
                if j > 0 { continue outer }
            }
        }
    }
}
