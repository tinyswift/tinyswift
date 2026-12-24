// expect-error: 10:31: 't' is borrowed and cannot be consumed
struct Token: ~Copyable {
    let id: Int
}
enum Slot: ~Copyable {
    case held(Token)
}
func peek(_ s: borrowing Slot) -> Token {
    switch s {
    case .held(let t): return t
    }
}
