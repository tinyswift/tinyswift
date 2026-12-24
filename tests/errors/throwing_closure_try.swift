struct E: Error {}
let f = { (x: Int) throws -> Int in
    if x < 0 { throw E() }
    return x
}
// expect-error: 7:7: call can throw but is not marked with 'try'
print(f(1))
