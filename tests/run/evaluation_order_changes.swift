// The same where methods, `inout` arguments and `try` change parts of things.
var log: [String] = []
func t<T>(_ x: T, _ n: String) -> T { log.append(n); return x }
func flush(_ s: String) { print(s, log.joined(separator: " ")); log = [] }
struct P { var a: Int; var xs: [Int] = []; mutating func add(_ n: Int) { a += n } }
struct E: Error {}
final class C { var x = [0, 0, 0]; var d: [String: Int] = [:]; var g: [String: [Int]] = [:]; var p = P(a: 0); var next: C? }
let c = C()
func cc() -> C { log.append("cc"); return c }
func tcc() throws -> C { log.append("cc"); return c }
func tt<T>(_ x: T, _ n: String) throws -> T { log.append(n); return x }
cc().x.append(t(4, "v")); flush("append")
cc().p.add(t(1, "v")); flush("add")
cc().g[t("k", "key"), default: []].append(t(1, "v")); flush("dappend")
cc().g[t("k", "key")]?.append(t(1, "v")); flush("opt append")
cc().g["none"]?.append(t(1, "v")); flush("none append")
cc().next?.x[t(0, "i")] = t(1, "v"); flush("nil chain")
c.next = C()
cc().next?.x[t(0, "i")] = t(1, "v"); flush("chain")
cc().x[t(0, "a")..<t(1, "b")] = [t(7, "v")]; flush("slice set")
var i = 0
func bump() -> Int { i += 1; return i }
c.x[i] = bump(); print(c.x, i)
c.x[i] += bump(); print(c.x, i)
var arr = [1, 2, 3]
func change() -> Int { arr.append(9); return 5 }
arr[0] = change(); print(arr)
arr[1] += change(); print(arr)
do {
    try tcc().x[tt(0, "i")] = tt(5, "v"); flush("try set")
    try tcc().x[tt(0, "i")] += tt(5, "v"); flush("try +=")
    try c.d[tt("q", "k"), default: tt(1, "def")] += tt(5, "v"); flush("try default")
    try c.d[tt("q", "k"), default: tt(1, "def")] += tt(5, "v"); flush("try default 2")
} catch {}
var counts = [1: P(a: 1)]
counts[1, default: P(a: t(5, "def"))].a += 1
counts[2, default: P(a: t(5, "def"))].a += 1
counts[2, default: P(a: 0)].xs.append(3)
flush("defaults")
print(counts[1]!.a, counts[2]!.a, counts[2]!.xs)
func io(_ a: inout Int, _ b: Int) { a += b }
io(&cc().x[t(0, "i")], t(2, "b")); flush("inout")
print(c.x, c.d, c.p.a, c.g)
swap(&cc().x[t(0, "i")], &cc().p.a); flush("swap")
struct Q { var v = [1, 2]; mutating func go() { v[t(0, "i")] = t(3, "v"); v[t(1, "j")] += t(3, "v"); flush("self \(v)") } }
var q = Q(); q.go()
struct R { var a = 0; mutating func add(_ n: Int) { a += n } }
final class D { var g: [String: [Int]] = ["k": []]; var o: R?; var q: R? = R(); func m(_ n: Int) {} }
let e = D()
var g = ["k": [1]]
g["none"]?.append(t(1, "v")); flush("local none")
g["k"]?.append(t(1, "v")); flush("local some")
e.g["none"]?.append(t(1, "v")); flush("none")
e.o?.add(t(1, "v")); flush("nil prop")
e.q?.add(t(1, "v")); flush("some prop")
var n: D? = nil
n?.m(t(1, "v")); flush("nil class")
n?.g["k"]?.append(t(1, "v")); flush("nil class 2")
var oa: [Int]? = nil
oa?.append(t(1, "v")); flush("nil arr")
oa?.sort(by: { _, _ in t(true, "x") }); flush("nil sort")
