// expect-error: 8:17: operator can throw but expression is not marked with 'try'
struct Bad: Error {}
func pos(_ x: Int) throws -> Bool {
    if x < 0 { throw Bad() }
    return x > 0
}
func run(_ flag: Bool) throws -> Bool {
    return flag && (try pos(1))
}
print(try run(true))
