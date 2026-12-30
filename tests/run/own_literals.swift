struct W: ExpressibleByIntegerLiteral, Equatable {
    var n: Int
    init(integerLiteral value: Int) { n = value }
}
struct F: ExpressibleByFloatLiteral, ExpressibleByIntegerLiteral {
    var x: Double
    init(floatLiteral v: Double) { x = v
    }
    init(integerLiteral v: Int) { x = Double(v) }
}
struct S: ExpressibleByStringLiteral {
    let s: String
    init(stringLiteral value: String) { s = value }
}
struct I: ExpressibleByStringInterpolation {
    let s: String
    init(stringLiteral value: String) { s = value }
}
enum B: ExpressibleByBooleanLiteral {
    case yes, no
    init(booleanLiteral v: Bool) { self = v ? .yes : .no }
}
struct N: ExpressibleByNilLiteral {
    var k = 7
    init(nilLiteral: ()) {}
}
struct Stack<T>: ExpressibleByArrayLiteral {
    var items: [T]
    init(arrayLiteral elements: T...) { items = elements }
}
struct Pairs: ExpressibleByDictionaryLiteral {
    var n = 0
    init(dictionaryLiteral elements: (String, Int)...) { for (k, v) in elements { print(k, v); n += v } }
}
struct C: ExpressibleByExtendedGraphemeClusterLiteral {
    let c: Character
    init(extendedGraphemeClusterLiteral value: Character) { c = value }
}
final class K: ExpressibleByIntegerLiteral {
    let n: Int
    init(integerLiteral value: Int) { n = value }
}
let w: W = 5
print(w.n, w == 5)
let f: F = 1.5, g: F = 2
print(f.x, g.x)
let s: S = "hi"
print(s.s)
let i: I = "a\(1 + 1)b"
print(i.s)
let b: B = true
print(b)
let n: N = nil
print(n.k)
let st: Stack<Int> = [1, 2, 3]
print(st.items)
let em: Stack<String> = []
print(em.items.count)
let p: Pairs = ["a": 1, "b": 2]
print(p.n)
let e: Pairs = [:]
print(e.n)
let c: C = "x"
print(c.c)
let k: K = 9
print(k.n)
let ws: [W] = [1, 2]
print(ws[1].n)
let o: W? = 3
print(o!.n)
func t(_ a: W, _ s: S) {
    print(a.n, s.s)
}
t(1, "z")
t(-4, "q")
func z<T: ExpressibleByIntegerLiteral>(_ t: T.Type) -> T {
    return 0
}
print(z(W.self).n, z(Int.self), z(Double.self))
let q = W(integerLiteral: 3)
print(q.n)
let d = 7 as W
print(d.n)
let dd: [String: S] = ["k": "v"]
print(dd["k"]!.s)
let nested: Stack<W> = [4, 5]
print(nested.items[1].n)
