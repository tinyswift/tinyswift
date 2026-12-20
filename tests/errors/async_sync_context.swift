// expect-error: 6:19: 'async' call in a function that does not support concurrency
func fetch() async -> Int {
    return 1
}
func run() {
    let x = await fetch()
    print(x)
}
