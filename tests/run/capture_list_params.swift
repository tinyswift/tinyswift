// `$0` in closures with a capture list.
var i = 1
let add = [1, 2].map { [i] in $0 + i }
let pairs = [3, 4].enumerated().map { [i, j = i * 10] in $0 * $1 + i + j }
let twice: (Int) -> Int = { [i] in
    let double = $0 * 2
    return double + i
}
i = 100
print(add, pairs, twice(3))
final class Counter {
    var n = 0
    func run(_ xs: [Int]) { xs.forEach { [weak self] in self?.n += $0 } }
}
let c = Counter()
c.run([1, 2, 3])
print(c.n)
let late = { [i] in i + 1 }
print(late())
