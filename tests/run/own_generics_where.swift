// Requirements that name generic parameters of the method itself.

struct Slot<Wrapped> {
    var value: Wrapped
    var number = 0
}

struct Shelf<Item> {
    var items: [Item]
    func values<W>() -> [W] where Item == Slot<W> { items.map(\.value) }
    func table<Key, Value>() -> [Key: Value] where Item == (Key, Value) {
        Dictionary(uniqueKeysWithValues: items)
    }
}
print(Shelf(items: [Slot(value: 1), Slot(value: 2)]).values())
print(Shelf(items: [("a", 1)]).table())

extension Array {
    func values<W>() -> [W] where Element == Slot<W> { map(\.value) }
    mutating func put<W>(_ value: W) where Element == Slot<W> { append(Slot(value: value)) }
    func flat<U>() -> [U] where Element == [U] { flatMap { $0 } }
}
var slots = [Slot(value: "a")]
slots.put("b")
print(slots.values(), [[1], [2, 3]].flat())

extension Sequence {
    func present<W>() -> [W] where Element == W? { compactMap { $0 } }
}
print([nil, 4, 5].present(), ["x", nil].present())

extension Optional {
    func joined<W>() -> W? where Wrapped == W? { self ?? nil }
}
let twice: Int?? = 5
let empty: Int?? = .some(nil)
print(twice.joined() ?? 0, empty.joined() ?? 0)
