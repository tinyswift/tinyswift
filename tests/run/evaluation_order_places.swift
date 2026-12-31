// The parts of expressions and of what is assigned to are evaluated from left to
// right.
var log: [String] = []
func t<T>(_ x: T, _ n: String) -> T { log.append(n); return x }
func flush(_ s: String) { print(s, log.joined(separator: " ")); log = [] }
struct P { var a: Int; var b: Int; subscript(i: Int, j: Int) -> Int { get { i + j } set { log.append("set\(newValue)") } } }
final class C { var x = [0, 0, 0]; var d: [String: Int] = [:]; var p = P(a: 0, b: 0); func m(_ a: Int, k: Int = t(9, "dflt")) -> C { self } }
let c = C()
func cc() -> C { log.append("cc"); return c }
_ = t(1, "a") + t(2, "b") * t(3, "c"); flush("arith")
cc().x[t(1, "i")] = t(5, "v"); flush("arr set")
cc().x[t(1, "i")] += t(5, "v"); flush("arr +=")
cc().d[t("k", "key")] = t(5, "v"); flush("dict set")
cc().d[t("k", "key"), default: t(0, "def")] += t(5, "v"); flush("dict default")
cc().d[t("z", "key"), default: t(0, "def")] += t(5, "v"); flush("dict default new")
cc().p[t(1, "i"), t(2, "j")] = t(3, "v"); flush("sub set")
cc().p[t(1, "i"), t(2, "j")] += t(3, "v"); flush("sub +=")
_ = P(a: t(1, "a"), b: t(2, "b")); flush("init")
_ = cc().m(t(1, "a")).m(t(2, "b"), k: t(3, "k")); flush("chain")
_ = (t(1, "a"), [t(2, "b"), t(3, "c")], [t("k", "k"): t(1, "v")]); flush("lits")
_ = t(false, "a") && t(true, "b") || t(true, "c"); flush("logic")
_ = t(nil as Int?, "a") ?? t(1, "b"); flush("??")
_ = t(1, "a") < t(2, "b"); _ = t("x", "a") > t("y", "b"); _ = t("x", "c") <= t("y", "d"); flush("cmp")
_ = "\(t(1, "a"))-\(t(2, "b"))"; flush("interp")
var (x, y) = (t(1, "a"), t(2, "b")); (x, y) = (t(y, "y"), t(x, "x")); flush("tuple")
swap(&c.x[t(0, "i")], &c.p.a); flush("swap")
func io(_ a: inout Int, _ b: Int) { a += b }
io(&cc().x[t(0, "i")], t(2, "b")); flush("inout")
_ = t(5, "a") ..< t(9, "b"); _ = t(5, "c") ... t(9, "d"); flush("range")
_ = [1, 2, 3][t(0, "lo")..<t(2, "hi")]; flush("slice")
_ = t([1], "a") + t([2], "b"); _ = t([1], "a") == t([2], "b"); flush("arrays")
_ = t(1, "a") as Int? == t(nil as Int?, "b"); flush("opt eq")
_ = min(t(3, "a"), t(1, "b"), t(2, "c")); flush("min")
_ = t([1: 2], "a")[t(1, "b")]; flush("dget")
let clo = { (a: Int, b: Int) in t(a, "in") }; _ = t(clo, "f")(t(1, "a"), t(2, "b")); flush("closure call")
_ = t(true, "c") ? t(1, "a") : t(2, "b"); flush("ternary")
print(c.x, c.d["k"]!, c.d["z"]!, c.d.count, x, y)
