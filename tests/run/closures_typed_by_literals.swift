// Closures whose parameters get their types from what they do with them.
let dbl = { $0 * 2 }
let isBig = { $0 > 10.5 }, name = { "<" + $0 + ">" }
let avg = { ($0 + $1) / 2.0 }
let label = { x in x == 0 ? "none" : "some" }
print(dbl(4), isBig(11), name("a"), avg(1, 2), label(0), [1, 2].map(dbl))
func f() { let neg = { -$0 + 1 }; print(neg(3)) }
f()
func twice<T>(_ f: @escaping (T) -> T) -> (T) -> T { { f(f($0)) } }
func compose<T>(_ fs: ((T) -> T)...) -> (T) -> T { { x in fs.reduce(x) { $1($0) } } }
print(twice { $0 + 1 }(3), twice({ "<" + $0 + ">" })("a"))
print(compose({ $0 + 1 }, { $0 * 2 })(5))
print(compose({ $0 + 1 }, { -$0 })(-5))
infix operator >>>: MultiplicationPrecedence
func >>> <A, B, C>(f: @escaping (A) -> B, g: @escaping (B) -> C) -> (A) -> C { { g(f($0)) } }
func pipe<A, B>(_ a: A, _ f: (A) -> B) -> B { f(a) }
func curry<A, B, C>(_ f: @escaping (A, B) -> C) -> (A) -> (B) -> C { { a in { b in f(a, b) } } }
let double = { $0 * 2 }
let add: (Int) -> (Int) -> Int = curry(+)
print(double(4), add(1)(2))
print(pipe(5, String.init), pipe(3, double))
let s = double >>> String.init
print(s(3))
print({ $0 * $0 }(7), { a, b in a + b }("x", "y"), { $0.count }([1, 2]))

// `nil` as the start of `reduce`.
func f(_ xs: [Int?]) -> Int? { return xs.reduce(nil) { a, b in if let a, let b { return a + b }; return a ?? b } }
func fold<R>(_ xs: [Int?], _ s: R, _ g: (R, Int?) -> R) -> R { var r = s; for x in xs { r = g(r, x) }; return r }
func h(_ xs: [Int?]) -> Int? { fold(xs, .none) { a, b in a ?? b } }
print(f([1, nil, 5]) as Any, h([nil, 2]) as Any)
