struct T: ~Copyable { var n = 1; deinit { print("T gone", n) } }
enum Slot: ~Copyable { case empty; case held(T) }
final class C { var slot = Slot.held(T()) }
func clear(_ c: C) { c.slot = .empty }
func f(_ c: C) -> Int {
    switch c.slot {
    case .empty: clear(c); return 0
    case .held(let t): return t.n
    }
}
let c = C(); print(f(c)); clear(c); print(f(c))
