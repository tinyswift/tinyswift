// flags: --no-alloc
// Functions, protocols, computed properties and loops without a heap.
protocol Shape { var area: Double { get }; mutating func grow(_ k: Double) }
extension Shape { func twice() -> Double { return area * 2 } }
struct Square: Shape { var side: Double; var area: Double { return side * side }; mutating func grow(_ k: Double) { side *= k } }
struct Circle: Shape { var r: Double; var area: Double { 3 * r * r }; mutating func grow(_ k: Double) { r += k } }
func total<S: Shape>(_ s: S, _ n: Int) -> Double { var c = s; for _ in 0..<n { c.grow(2) }; return c.twice() }
print(total(Square(side: 1), 3), total(Circle(r: 1), 2))
struct Clock {
    static var ticks = 0
    static let zero = Clock(h: 0, m: 0)
    var h: Int
    var m: Int
    var minutes: Int { get { h * 60 + m } set { h = newValue / 60; m = newValue % 60 } }
    subscript(i: Int) -> Int { get { i == 0 ? h : m } set { if i == 0 { h = newValue } else { m = newValue } } }
    init(h: Int, m: Int) { self.h = h; self.m = m; Clock.ticks += 1 }
    init(_ total: Int) { self.init(h: total / 60, m: total % 60) }
    static func make(_ total: Int) -> Clock? { if total < 0 { return nil }; return Clock(total) }
    mutating func reset() { self = Clock.zero }
}
var c = Clock.make(125)!
print(c, Clock.make(-1) == nil ? "none" : "some", Clock.ticks)
c.minutes += 61
c[1] += 3
print(c.h, c.m, c.minutes, c[0])
c.reset()
print(c)
var opt: Clock? = c
opt?.minutes = 77
opt?[0] = 5
if var o = opt { o.h = 1; print(o, opt!) }
func fact(_ n: Int) -> Int {
    let one = 1
    let start = Clock(h: n, m: 2)
    func go(_ k: Int, _ acc: Int) -> Int { return k <= one ? acc + start.m : go(k - 1, acc * k) }
    func twice(_ k: Int) -> Int { return go(k, 1) * 2 + one }
    return twice(n) + go(3, start.h)
}
print(fact(5))
func early(_ x: Int?) -> Int { guard let v = x, v > 2 else { return -1 }; defer { Clock.ticks = 100 }; return v + Clock.ticks }
print(early(nil), early(1), early(5), Clock.ticks)
let f: (Int) -> Int = fact
func twice(_ g: (Int) -> Int, _ x: Int) -> Int { return g(g(x)) }
print(twice({ $0 + 1 }, 3), twice(f, 1), "abc" < "abd", "abc" == "abc", "é".count)
let s: String? = "x"
print(s ?? "none", s == nil, (s, 1))
var total2 = 0
outer: for i in stride(from: 10, to: 0, by: -3) { for j in 0...i { if j == 5 { continue outer }; total2 += j } }
print(total2, min(3, 2), max(2.5, 1), abs(-3))
print(Int8(truncatingIfNeeded: 300), UInt16(clamping: -3), Int("12") ?? 0, Int("x") == nil, Double("2.5")!)
var x: UInt32 = 0xffff_0000
x >>= 4; x &+= 5
print(x, x.leadingZeroBitCount, 1e100, -0.0, 1.0 / 3, Float(0.1))
