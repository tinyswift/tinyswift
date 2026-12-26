// Local functions as values.
func f() {
    var n = 1
    func add(_ x: Int, to y: Int) -> Int { n += 1; return x + y + n }
    let g = add
    print(g(1, 2), n)
    let h: (Int, Int) -> Int = add
    print(h(1, 2), n)
    print([1, 2, 3].reduce(0, add), n)
    func opt(_ x: Int) -> Int? { return x > 1 ? x + n : nil }
    print([1, 2].compactMap(opt))
    var fs: [(Int, Int) -> Int] = [add, { $0 * $1 }]
    fs.append(add)
    print(fs[2](1, 1), n)
}
f()
