// Generic parameters and associated types limited to an instance of a generic class.
class Base<T> { var v: T; init(_ v: T) { self.v = v }; func get() -> T { v }; func same(_ o: Base<T>) -> T { o.v } }
class D: Base<Int> {}
class G<U>: Base<[U]> { func first() -> U? { v.first } }
protocol P { associatedtype Item; associatedtype Box: Base<Item>; func box() -> Box }
struct S: P { typealias Item = Int; func box() -> D { D(5) } }
func unbox<X: P>(_ x: X) -> X.Item { x.box().v }
protocol Q where Self: Base<Int> {}
extension D: Q {}
func q<X: Q>(_ x: X) -> Int { x.v }
func k<A, B: G<A>, C: Base<B>>(_ c: C) -> A? { c.v.first() }
struct W<T, C: Base<T>> { var c: C; var t: T { c.v }; mutating func set(_ t: T) { c.v = t } }
extension Base where T: Base<Int> { func deep() -> Int { v.v } }
extension Optional where Wrapped: Base<Int> { var orZero: Int { self?.v ?? 0 } }
func over<T>(_ t: T) -> String { "any" }
func over<T: Base<Int>>(_ t: T) -> String { "base" }
func takes<T: Base<Int>>(_ t: T) -> Int { let b: Base<Int> = t; return b.v + t.same(b) }
class K<T: Base<Int>>: Base<T> { func n() -> Int { v.v } }
print(unbox(S()), q(D(6)), k(Base(G([1, 2]))) ?? 0)
var w = W(c: D(1)); w.set(8); print(w.t)
print(Base(D(3)).deep(), (nil as D?).orZero, Optional(D(2)).orZero, over(D(1)), over(1), takes(D(4)), K(D(11)).n())

class M: Base<Int> { func more() -> Int { v * 2 } }
class E<U>: Base<[U]> {}
func f<T: Base<Int>>(_ t: T) -> Int { t.get() + t.v }
func g<T: Base<U>, U: CustomStringConvertible>(_ t: T) -> String { "\(t.get())" }
func h<T, U>(_ t: T) -> U where T: Base<[U]> { t.v[0] }
struct T1<T: Base<Int>> { let t: T; func x() -> Int { t.get() } }
protocol P1 { associatedtype A: Base<Int>; var a: A { get } }
struct Q1: P1 { let a: M }
func p<X: P1>(_ x: X) -> Int { x.a.get() }
extension Array where Element: Base<Int> { func sum() -> Int { var s = 0; for e in self { s += e.get() }; return s } }
func o(_ b: some Base<Int>) -> Int { b.get() }
func r() -> some Base<Int> { M(9) }
class Rec<Me> { func me() -> Me? { self as? Me } }
class R2: Rec<R2> { let n = 4 }
func rec<T: Rec<T>>(_ t: T) -> T? { t.me() }
print(f(M(3)), g(M(4)), h(E(["a"])), T1(t: M(5)).x(), p(Q1(a: M(6))), [M(1), M(2)].sum(), o(M(7)), r().get())
print(rec(R2())!.n, f(Base(8)))
