// Noncopyable enums: payloads are moved, switch and if-case borrow, and
// consuming methods and parameters take ownership.
struct Token: ~Copyable {
    let id: Int
    deinit { print("drop token", id) }
}
enum Slot: ~Copyable {
    case empty
    case held(Token)
    case pair(Token, Int)

    var isEmpty: Bool {
        switch self {
        case .empty: return true
        default: return false
        }
    }

    func describe() -> String {
        switch self {
        case .empty: return "empty"
        case .held(let t): return "held \(t.id)"
        case .pair(let t, let n): return "pair \(t.id) x\(n)"
        }
    }

    consuming func release() {
        print("releasing", describe())
    }
}
func take(_ s: consuming Slot) {
    print("took", s.describe())
}
func peek(_ s: borrowing Slot) -> Bool {
    if case .held(let t) = s {
        return t.id > 1
    }
    return false
}
func demo() {
    let a = Slot.held(Token(id: 1))
    print(a.describe(), a.isEmpty, peek(a))
    take(a)
    var b = Slot.pair(Token(id: 2), 3)
    print(peek(b))
    b = .held(Token(id: 4))
    print(b.describe())
    b.release()
    let c = Slot.empty
    print(c.describe(), c.isEmpty)
    print("end")
}
demo()
