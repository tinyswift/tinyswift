// flags: --strict-memory-safety
// expect-error: 6:17: expression uses unsafe constructs but is not marked with 'unsafe'
func first(_ p: UnsafePointer<Int>) -> Int {
    let a = unsafe p[0]
    let b = a + 1
    let c = b + p[1]
    return c
}
