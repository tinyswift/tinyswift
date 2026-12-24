// expect-error: 13:10: 'a' used after consume
struct Token: ~Copyable {
    let id: Int
}
enum Slot: ~Copyable {
    case empty
    case held(Token)
}
func take(_ s: consuming Slot) {}
func demo() {
    let a = Slot.held(Token(id: 1))
    take(a)
    take(a)
}
demo()
