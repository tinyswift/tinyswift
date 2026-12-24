func apply(_ f: () -> Void) {
    f()
}
// expect-error: 7:19: escaping closure captures 'inout' parameter 'x'
func bump(_ x: inout Int) {
    apply { x += 1 }
    let later = { x += 1 }
    later()
}
