// `Self` in a generic type or an extension of a built-in one, which another
// type's member uses first.
struct Box<T> {
    var value: T
    func me() -> Self { self }
    static func make(_ value: T) -> Self { Self(value: value) }
}
extension Array {
    func doubled() -> Self { self + self }
}
struct User {
    func text() -> String { Box(value: "a").me().value }
    static func number() -> Int { Box<Int>.make(4).me().value }
    func count() -> Int {
        let xs = ["a"]
        return xs.doubled().count
    }
}
print(User().text(), User.number(), User().count())
