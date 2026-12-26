// expect-error: 6:7: expression is 'async' but is not marked with 'await'
func fetch(_ i: Int) async -> Int {
    return i
}
async let n = fetch(1)
print(n)
