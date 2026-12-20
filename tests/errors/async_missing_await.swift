// expect-error: 6:13: expression is 'async' but is not marked with 'await'
func fetch() async -> Int {
    return 1
}
func run() async {
    let x = fetch()
    print(x)
}
