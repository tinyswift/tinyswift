// Tuples and functions as an `Any`: printed, told apart and cast back.

struct Box {
    var content: Any
}

func kind(_ x: Any) -> String {
    switch x {
    case let t as (Int, Int): return "pair \(t.0 + t.1)"
    case let f as () -> Int: return "function \(f())"
    case let p as (x: Double, y: [Int]): return "named \(p.x) \(p.y)"
    case is (Int) -> Int: return "function of an Int"
    case is Void: return "nothing"
    default: return "other \(x)"
    }
}

func shown<T>(_ x: T) -> String {
    let a: Any = x
    return "\(a)"
}

func list(_ xs: Any...) {
    for x in xs {
        print(x, terminator: "; ")
    }
    print()
}

func casts() {
    let a: Any = (1, "x")
    print(a)
    if let (n, s) = a as? (Int, String) {
        print(n, s)
    }
    print(a is (Int, Int), a is (Int, String), a is Int, a as! (Int, String))
    let f: Any = { (x: Int) in x + 1 }
    if let g = f as? (Int) -> Int {
        print(g(2))
    }
    print(f is (String) -> Int, f is () -> Void)
    let all: [Any] = [1, (2, 3), "s", (x: 1.5, y: [1]), { () -> Int in 4 }, f, ()]
    print(all.map(kind))
    let named: [String: Any] = ["t": (1, 2), "k": 3]
    print((named["t"] as? (Int, Int))?.1 ?? 0, named["k"] is (Int, Int))
    print(Box(content: (1, "a")))
    let many: Any = [(1, 2), (3, 4)]
    print(many, (many as? [(Int, Int)])?.count ?? 0)
    print(((1, 2), (3, (4, "5"))) as Any)
    list((1, 2), "a", (a: 1, b: 2.5))
    print(shown((1, 2)), shown("q"), shown((x: 1, 2.5)))
}

final class Counter {
    let n: Int
    init(_ n: Int) {
        self.n = n
    }
    deinit {
        print("bye", n)
    }
}

// What they hold lives as long as they do.
func objects() {
    let a: Any = (Counter(1), "x" + "y")
    if let (c, s) = a as? (Counter, String) {
        print(c.n, s)
    }
    let c = Counter(2)
    let f: Any = { () -> Int in c.n }
    if let g = f as? () -> Int {
        print(g())
    }
    let both: [Any] = [a, f]
    print(both.count)
    let change: Any = { (x: inout Int) in x += 1 }
    var k = 1
    if let g = change as? (inout Int) -> Void {
        g(&k)
    }
    print(k)
}

struct Pair<T, U> {
    var t: T
    var u: U
}

casts()
objects()
let pair: Any = Pair(t: (1, 2), u: { 3 })
print(pair is Pair<(Int, Int), () -> Int>, (pair as! Pair<(Int, Int), () -> Int>).u())
