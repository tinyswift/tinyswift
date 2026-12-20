// expect-trap: Error raised at top level
enum E: Error {
    case bad
}
func f(_ x: Int) throws {
    if x == 2 {
        throw E.bad
    }
    print("ok \(x)")
}
try f(1)
try f(2)
print("unreachable")
