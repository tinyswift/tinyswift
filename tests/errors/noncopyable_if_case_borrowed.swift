// expect-error: 11:13: 's' is borrowed and cannot be consumed
struct Token: ~Copyable {
    let id: Int
    deinit { print("drop token", id) }
}
enum Slot: ~Copyable {
    case empty
    case held(Token)
}
func peek(_ s: borrowing Slot) -> Bool {
    if case .held(let t) = s {
        return t.id > 1
    }
    return false
}
