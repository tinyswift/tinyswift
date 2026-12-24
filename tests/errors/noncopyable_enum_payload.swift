// expect-error: 7:10: associated value 'held' of 'Copyable'-conforming enum 'Slot' has non-Copyable type 'Token'
struct Token: ~Copyable {
    let id: Int
}
enum Slot {
    case empty
    case held(Token)
}
