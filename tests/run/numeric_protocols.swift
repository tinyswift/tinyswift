struct V: AdditiveArithmetic { var x: Int; static let zero = V(x: 0); static func + (a: V, b: V) -> V { V(x: a.x + b.x) }; static func - (a: V, b: V) -> V { V(x: a.x - b.x) } }
func sum<T: AdditiveArithmetic>(_ xs: [T]) -> T { xs.reduce(.zero, +) }
print(sum([V(x: 1), V(x: 2)]).x, sum([1, 2]), sum([1.5]))
var v = V(x: 1); v += V(x: 2); print(v)
struct Frac: Numeric { var n: Int; init(integerLiteral v: Int) { n = v }; init(_ n: Int) { self.n = n }; init?<T: BinaryInteger>(exactly s: T) { n = Int(s) }
    var magnitude: Int { abs(n) }; static func + (a: Self, b: Self) -> Self { .init(a.n + b.n) }
    static func - (a: Self, b: Self) -> Self { .init(a.n - b.n) }; static func * (a: Self, b: Self) -> Self { .init(a.n * b.n) }; static func *= (a: inout Self, b: Self) { a = a * b } }
func sq<T: Numeric>(_ x: T) -> T { x * x + 1 }
print(sq(Frac(3)).n, sq(2), [Frac(1), 2].reduce(0, +).n)
