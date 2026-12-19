final class Tracker {
    let name: String
    init(_ name: String) {
        self.name = name
        print("open \(name)")
    }
}

func simple() {
    print("start")
    defer { print("deferred 1") }
    defer { print("deferred 2") }
    print("end")
}

func early(_ x: Int) -> Int {
    var log = "log:"
    defer { print(log) }
    let t = Tracker("early\(x)")
    defer { print("using \(t.name) before release") }
    if x > 10 {
        log += " big"
        return x * 2
    }
    log += " small"
    return x
}

func loops() {
    for i in 0..<4 {
        defer { print("after iteration \(i)") }
        if i == 1 { continue }
        if i == 3 { break }
        print("body \(i)")
    }
    var n = 0
    outer: while true {
        defer { n += 1 }
        while true {
            defer { print("inner exit with n = \(n)") }
            if n >= 2 { break outer }
            break
        }
    }
    print("n = \(n)")
}

func nested() {
    defer { print("outer defer") }
    do {
        defer { print("block defer") }
        print("in block")
    }
    defer {
        for k in 0..<2 {
            defer { print("defer loop \(k)") }
        }
    }
    print("after block")
}

struct Counter {
    var count = 0
    mutating func next() -> Int {
        defer { count += 1 }
        return count
    }
}

func counter() -> Int {
    var c = Counter()
    let a = c.next()
    let b = c.next()
    let d = c.next()
    print(a, b, d)
    return c.count
}

func sw(_ v: Int) {
    switch v {
    case 0:
        defer { print("case 0 cleanup") }
        print("zero")
    case let k where k > 5:
        let label = "big \(k)"
        defer { print("cleanup \(label)") }
        print(label)
    default:
        print("other")
    }
}

func guarded(_ s: String?) {
    defer { print("guarded done") }
    guard let s = s else {
        print("nil")
        return
    }
    print("got \(s)")
}

simple()
print(early(3))
print(early(20))
loops()
nested()
print(counter())
sw(0)
sw(7)
sw(2)
guarded(nil)
guarded("x")

defer { print("top-level defer runs last") }
print("script end")
