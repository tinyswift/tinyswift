// expect-trap: overlapping accesses to 'C.slot', but modification requires exclusive access
// A `switch` over a noncopyable property uses it while its cases run.
struct T: ~Copyable { var n = 1; deinit { print("T gone", n) } }
enum Slot: ~Copyable { case empty; case held(T) }
final class C { var slot = Slot.held(T()) }
func clear(_ c: C) { c.slot = .empty }
func f() {
    let c = C()
    switch c.slot {
    case .empty: print("empty")
    case .held(let t): clear(c); print("held", t.n)
    }
}
f()
