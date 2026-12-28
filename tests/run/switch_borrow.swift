// Other code may read what a `switch` over a noncopyable value uses.
struct T: ~Copyable { var n = 1; deinit { print("T gone", n) } }
enum Slot: ~Copyable { case empty; case held(T) }
final class C { var slot = Slot.held(T()); var k = 0 }
func look(_ c: C) { switch c.slot { case .empty: print("e"); case .held(let t): print("h", t.n) } }
func f() {
    let c = C()
    switch c.slot {
    case .empty: print("empty")
    case .held(let t): look(c); c.k = 2; print("held", t.n)
    }
    c.slot = .empty
    look(c)
}
f()
