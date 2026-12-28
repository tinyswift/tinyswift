// What an initializer may use before all properties are set.
struct Range2 {
    var low: Int
    var high: Int
    var note: String?
    init(_ a: Int, _ b: Int) {
        low = a
        print("low", low, self.low + 1, note ?? "none")
        low += 1
        if b > low {
            high = b
        } else {
            high = low
            print("raised", high)
        }
        show()
        defer { print("done", high) }
        high += 1
    }
    func show() { print(low, high) }
}
class Base {
    var b = 1
    func f() -> Int { return b }
}
class Sub: Base {
    let c: Int
    var d: Int
    var g: () -> Int
    init(_ n: Int) {
        var total = 0
        repeat {
            d = n + total
            total += 1
        } while d < 3
        c = d * 2
        g = { 0 }
        super.init()
        g = { [c] in c + 1 }
        b = f() + 1
        func twice() -> Int { return self.b * 2 }
        d = twice()
    }
}
struct Pair {
    let x: Int
    let y: Int
    init(x: Int, y: Int) {
        self.x = x
        self.y = y
    }
    init(both n: Int) {
        let m = n + 1
        self.init(x: n, y: m)
        print("both", x, y)
    }
}
print(Range2(1, 5).high, Range2(4, 2).high)
let s = Sub(2)
print(s.b, s.c, s.d, s.g())
let p = Pair(both: 3)
print(p.x + p.y)
