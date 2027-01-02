// Local functions that change variables of the closure around them, where
// the closure says what a generic function gives.
func run<T>(_ body: () -> T) -> T { body() }
func wait<T>(_ body: () async -> T) async -> T { await body() }

let sum = run {
    var left = [1, 2, 3]
    func next() -> Int { left.removeLast() }
    return next() * 10 + next()
}
print(sum)

let words = await wait {
    var words: [String] = []
    func add(_ word: String) {
        var count = 0
        let twice = {
            words.append(word)
            count += 1
        }
        twice()
        twice()
        words.append("\(count)")
    }
    add("a")
    await Task.yield()
    add("b")
    return words
}
print(words)

func countdown(_ from: Int) -> [Int] {
    run {
        var seen: [Int] = []
        func go(_ n: Int) {
            seen.append(n)
            if n > 0 { go(n - 1) }
        }
        go(from)
        return seen
    }
}
print(countdown(3))
