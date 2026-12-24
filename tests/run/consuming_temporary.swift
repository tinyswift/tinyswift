// A temporary passed to a consuming parameter dies when the callee is done.
struct Token: ~Copyable {
    let id: Int
    deinit { print("drop token", id) }
}
func take(_ t: consuming Token) -> Int {
    return t.id
}
print(take(Token(id: 1)))
func demo() { print(take(Token(id: 2))) }
demo()
