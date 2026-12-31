// Initializers of generic types as arguments: the values say what the types
// are.
struct Box<T> {
    var value: T
}
struct Pair<A, B> {
    let a: A
    let b: B
    init(_ a: A, _ b: B) {
        self.a = a
        self.b = b
    }
}
final class Node<T> {
    let item: T
    init(item: T) { self.item = item }
}
print([1, 2].map(Box.init).map(\.value))
print(zip([1, 2], ["a", "b"]).map(Pair.init).map { "\($0.a)\($0.b)" })
print(["x", "y"].map(Node.init).map { $0.item })
let some: Int? = 4
print(some.map(Box.init(value:))!.value)
let rows = [1, 2, 3, 4, 5]
print([rows.prefix(2), rows.dropFirst(3)].map(Array.init), ["ab", "c"].map(Array.init))
print([[1, 1], [2, 3]].map(Set.init).map(\.count))
