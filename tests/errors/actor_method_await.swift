// expect-error: 7:13: expression is 'async' but is not marked with 'await'
actor Counter {
    var count = 0
    func bump() -> Int { count += 1; return count }
}
func use(_ c: Counter) async {
    let n = c.bump()
    print(n)
}
