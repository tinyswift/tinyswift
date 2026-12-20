// expect-error: 6:20: errors thrown from here are not handled because the enclosing catch is not exhaustive
enum E: Error { case a, b }
func f() throws -> Int { throw E.a }
func g() -> Int {
    do {
        return try f()
    } catch E.a {
        return 0
    }
}
