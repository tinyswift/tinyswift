// Operators that the program declares, and functions for the ones that Swift has.
infix operator +++ : AdditionPrecedence
infix operator ** : Power
precedencegroup Power { higherThan: MultiplicationPrecedence associativity: right }
prefix operator √
postfix operator ++
infix operator <>
struct V: Equatable {
    var x: Int, y: Int
    static func +++ (a: V, b: V) -> V { V(x: a.x + b.x, y: a.y + b.y) }
    static func + (a: V, b: V) -> V { V(x: a.x + b.x, y: a.y + b.y) }
    static func * (a: V, k: Int) -> V { V(x: a.x * k, y: a.y * k) }
    static func * (k: Int, a: V) -> V { a * k }
    static func += (a: inout V, b: V) { a = a + b }
    static func *= (a: inout V, k: Int) { a = a * k }
    static prefix func - (a: V) -> V { V(x: -a.x, y: -a.y) }
    static func & (a: V, b: V) -> Bool { a.x == b.x }
    static func << (a: V, b: Int) -> V { V(x: a.x << b, y: a.y << b) }
}
func ** (a: Int, b: Int) -> Int { var r = 1; for _ in 0..<b { r *= a }; return r }
prefix func √ (x: Double) -> Double { x.squareRoot() }
postfix func ++ (x: inout Int) -> Int { x += 1; return x - 1 }
func <> <T: Equatable>(a: T, b: T) -> Bool { a != b }
var v = V(x: 1, y: 2)
v += V(x: 1, y: 1)
v *= 3
print(v, -v, v +++ v * 2, 2 * v, v & v, v << 2)
print(2 ** 3 ** 2, 2 * 3 ** 2, √16.0 + 1)
var n = 5
print(n++, n, n++)
print(1 <> 2, "a" <> "a")
print([1, 2, 3].reduce(0, +), [2, 3].reduce(1, **), [v, v].reduce(V(x: 0, y: 0), +++))
print([4.0].map(√))
let f: (Int, Int) -> Int = (**)
print(f(2, 5))
