func store(_ f: @escaping () -> Void) {
    f()
}
// expect-error: 6:13: escaping closure captures 'inout' parameter 'x'
func bump(_ x: inout Int) {
    store { x += 1 }
}
