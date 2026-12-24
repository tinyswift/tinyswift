struct E: Error {}
func apply(_ h: (Int) throws -> Int) rethrows -> Int {
    return try h(1)
}
func risky(_ x: Int) throws -> Int {
    if x > 0 { throw E() }
    return x
}
// expect-error: 11:7: call can throw but is not marked with 'try'
print(apply { $0 + 1 })
print(apply(risky))
