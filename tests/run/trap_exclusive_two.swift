// expect-trap: Fatal error: overlapping accesses to 'Pair.left', but modification requires exclusive access
final class Pair {
    var left = 1
    var right = 2
}

func exchange(_ a: inout Int, _ b: inout Int) {
    let old = a
    a = b
    b = old
}

func mix(_ p: Pair, _ q: Pair) {
    exchange(&p.left, &q.left)
}

let p = Pair()
exchange(&p.left, &p.right)
print(p.left, p.right)
let q = Pair()
mix(p, q)
print(p.left, q.left)
mix(p, p)
