// expect-error: 4:12: escaping closure captures 'inout' parameter 'x'
func f(_ x: inout Int) -> () -> Void {
    func inc() { x += 1 }
    return inc
}
