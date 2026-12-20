// expect-error: 5:17: errors thrown from here are not handled
struct E: Error {}
func f() throws -> Int { throw E() }
func g() -> Int {
    let x = try f()
    return x
}
