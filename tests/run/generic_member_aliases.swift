// Generic type aliases in types.
struct Holder<A> {
    typealias Pair<T> = (T, A)
    typealias Lists<K: Hashable> = [K: [A]]
    var pairs: [Pair<Int>] = []
    func make<T>(_ t: T, _ a: A) -> Pair<T> { return (t, a) }
}
enum Space { typealias Two<X> = (X, X) }
let t: Space.Two<Int> = (1, 2)
print(t)
var h = Holder<String>()
h.pairs.append((1, "a"))
print(h.pairs, h.make(2.5, "z"))
let l: Holder<Bool>.Lists<String> = ["a": [true]]
print(l)
func f() { typealias Opt<T> = T?; let x: Opt<Int> = 5; print(x!) }
f()
