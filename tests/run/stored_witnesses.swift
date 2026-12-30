// Stored properties for what the extension of a protocol gives, too.
protocol Counted {
    var count: Int { get }
    var name: String { get }
    static var kind: String { get }
}
extension Counted {
    var count: Int { 5 }
    var name: String { "none" }
    static var kind: String { "plain" }
}
struct Box: Counted {
    let count: Int
    static let kind = "box"
}
struct Pair<T>: Counted {
    let count: Int
    var name: String
    let value: T
}
final class Shelf: Counted {
    var count = 3
}
func show<C: Counted>(_ c: C) {
    print(c.count, c.name, C.kind)
}
show(Box(count: 2))
show(Pair(count: 4, name: "pair", value: 1.5))
show(Shelf())
let all: [any Counted] = [Box(count: 7), Shelf()]
print(all.map { $0.count })

// `Collection` has a `count` of its own.
struct Repeated<T>: RandomAccessCollection {
    let count: Int
    let element: T
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(i: Int) -> T { element }
}
print(Array(Repeated(count: 3, element: "a")), Repeated(count: 2, element: 1).map { $0 + 1 })
