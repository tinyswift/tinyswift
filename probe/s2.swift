struct T: ~Copyable { var n = 1; deinit { print("T gone", n) } }
final class C { var t: T? = T() }
func f() {
    let c = C()
    switch c.t {
    case .none: print("empty")
    case .some(let t): print("held", t.n); c.t = nil
    }
}
f()
