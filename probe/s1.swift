struct T: ~Copyable { var n = 1; mutating func up() { n += 1 } ; deinit { print("T gone", n) } }
enum Slot: ~Copyable { case empty; case held(T) }
nonisolated(unsafe) var slot = Slot.held(T())
func clear() { slot = .empty }
func f() {
    switch slot {
    case .empty: print("empty")
    case .held(let t): print("held", t.n); clear()
    }
}
f()
