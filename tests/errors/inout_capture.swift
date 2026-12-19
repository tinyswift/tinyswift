// expect-error: 3:14: escaping closure captures 'inout' parameter 'a'
func f(_ a: inout Int) -> () -> Int {
    return { a }
}
