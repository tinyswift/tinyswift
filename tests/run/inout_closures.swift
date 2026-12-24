// Non-escaping closures may use `inout` parameters.
func apply(_ f: (Int) -> Void) {
    f(1)
    f(2)
}

func sumAll(_ xs: [Int], into total: inout Int) {
    xs.forEach { total += $0 }
}

func addTwice(_ x: inout Int) {
    apply { x += $0 }
}

func countEvens(_ xs: [Int], _ n: inout Int) {
    let evens = xs.filter { $0 % 2 == 0 && n >= 0 }
    n += evens.count
}

struct Acc {
    var total = 0
}

func bump(_ a: inout Acc) {
    apply { step in
        apply { a.total += $0 * step }
    }
}

func fill(_ xs: inout [Int]) {
    apply { xs.append($0) }
    [7, 8].forEach { xs.append($0) }
}

var t = 5
sumAll([1, 2, 3], into: &t)
print(t)
addTwice(&t)
print(t)
countEvens([1, 2, 3, 4], &t)
print(t)
var acc = Acc()
bump(&acc)
print(acc.total)
var xs = [0]
fill(&xs)
print(xs)
