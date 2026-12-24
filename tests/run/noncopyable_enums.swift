// Noncopyable enums: payloads are moved, switch borrows, if case consumes,
// and consuming methods and parameters take ownership.
struct Token: ~Copyable {
    let id: Int
    deinit { print("drop token", id) }
}
enum Slot: ~Copyable {
    case empty
    case held(Token)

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
    switch s {
    case .held(let t): return t.id > 1
    case .empty: return false
    }
}
func open(_ s: consuming Slot) -> Int {
    if case .held(let t) = s {
        print("opened")
        return t.id
    }
    return 0
}
func demo() {
    let a = Slot.held(Token(id: 1))
    print(a.describe(), a.isEmpty, peek(a))
    take(a)
    var b = Slot.held(Token(id: 2))
    print(peek(b))
    b = .held(Token(id: 4))
    print(b.describe())
    b.release()
    let c = Slot.empty
    print(c.describe(), c.isEmpty)
    print(open(Slot.held(Token(id: 5))))
    print(open(c))
    print("end")
}
demo()
