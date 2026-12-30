// Generic types without their type arguments, which the values give.
struct Box<T> { var v: T; init(_ v: T) { self.v = v }; static func make(_ v: T) -> Box { Box(v) }; static var zero: Box<Int> { Box<Int>(0) }
    func same() -> T { let b: Box = Box(v); return b.v } }
enum E2<T> { case First, Second(T) }
class Base<T> { var v: T; init(_ v: T) { self.v = v } }
class D: Base<String> {}
let s: Set = [1, 2, 2]
let a: Array = [1, 2]
let d: Dictionary = ["a": 1]
let b: Box = .init(5)
let b2: Box = .make("x")
let b3: Box? = .make(2.5)
let bs: [Box] = [Box(1), Box(2)]
let e: E2 = .Second(5)
var e2: E2 = .Second("a"); e2 = .First
let c: Base = D("d")
let o: Optional = 5
let dd: [String: Array] = ["a": [1]]
struct F { var a: Array = [1.5]; static let e: E2 = .Second(true); let b: Box = Box(3) }
func f() { let xs: Array = ["q"]; let t: (Box, Int) = (Box(1), 2); print(xs, t.0.v) }
f()
print(s.count, a, d, b.v, b2.v, b3!.v, bs.count, e, e2, c.v, o ?? 0, dd, F().a, F.e, F().b.v)
print([1, 2] as Array, Box("k").same(), ([3, 3] as Set).count)
