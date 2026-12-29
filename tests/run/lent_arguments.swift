struct In: ~Copyable { var n = 1; mutating func up() { n += 1 } }
struct Pair: ~Copyable { var a = In(); var b = In() }
func both(_ a: borrowing In, eat b: consuming In) { print(a.n, b.n) }
func with(_ f: () -> Void, _ k: borrowing In) { f(); print(k.n) }
func num(_ n: Int, eat b: consuming In) { print(n, b.n) }
struct H: ~Copyable {
    var v = In()
    func on(_ m: consuming In, _ n: Int) { print(v.n, m.n, n) }
    func twice() { on(In(), v.n) }
    consuming func gone() { both(In(), eat: v) }
}
func f() {
    let p = Pair()
    both(p.a, eat: p.b)
    let x = In()
    with({ print(x.n) }, x)
    num(x.n, eat: x)
    let h = H()
    h.twice()
    h.gone()
}
f()
