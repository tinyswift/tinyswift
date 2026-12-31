// Tuples and arrays in an array literal whose parts take their types from
// the other elements.
enum Kind: Equatable {
    case small, large(Int)
}

for (name, kind) in [("a", Kind.small), ("b", .large(3)), ("c", .small)] {
    print(name, kind, kind == .small)
}
let later = [(1, .small), (2, Kind.large(1))]
print(later[0].1 == .small, later.count)
let nested = [(1, []), (2, [3, 4]), (3, [])]
print(nested.map { $0.1.count })
let rows = [[Kind.small], [.large(2), .small], []]
print(rows.map(\.count), rows[1][0] == .large(2))
let optional = [("a", nil), ("b", 2), ("c", 3)]
print(optional.map { $0.1 ?? -1 })
let labeled = [(name: "x", size: 1.5), (name: "y", size: nil), (name: "z", size: 2)]
for entry in labeled {
    print(entry.name, entry.size.map { "\($0)" } ?? "none")
}

// The associated type that a property says, in the type of another one.
struct Item: Identifiable {
    let id: Int
    var name: String
}
struct Shop {
    var items: [Item.ID: Item] = [:]
}
var shop = Shop()
shop.items[7] = Item(id: 7, name: "pen")
print(shop.items[7]?.name ?? "none")
