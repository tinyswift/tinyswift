// expect-error: 5:13: call can throw but is not marked with 'try'
struct E: Error {}
func f() throws -> Int { throw E() }
func g() throws -> Int {
    let x = f()
    return x
}
