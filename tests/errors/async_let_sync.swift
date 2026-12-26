// expect-error: 6:15: 'async let' in a function that does not support concurrency
func fetch(_ i: Int) async -> Int {
    return i
}
func f() {
    async let n = fetch(1)
}
f()
