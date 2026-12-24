// flags: --strict-memory-safety
// expect-error: 5:5: expression uses unsafe constructs but is not marked with 'unsafe'
func reset(_ p: UnsafeMutablePointer<Int>) {
    unsafe p[0] = 0
    p.pointee = 1
}
