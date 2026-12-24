// expect-error: 6:9: expression is 'async' but is not marked with 'await'
func fetch(_ i: Int) async -> Int {
    return i
}
let f: (Int) async -> Int = { x in await fetch(x) }
let n = f(1)
print(n)
