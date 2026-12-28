// A generic function's signature may name a generic type whose methods
// don't make sense for every type.
struct Pile<Item: Comparable> {
    var items: [Item] = []
    func biggest() -> Item? { items.max() }
}
struct Named<Item> {
    let name: String
    let item: Item
    func shown() -> String { "\(name): \(item)" }
}
func pile<Item: Comparable>(_ items: [Item]) -> Pile<Item> { Pile(items: items) }
func named<Item>(_ item: Item, _ name: String) -> Named<Item> { Named(name: name, item: item) }
func inner<Item>(_ n: Named<Named<Item>>) -> Named<Item> { n.item }
print(pile(["b", "c", "a"]).biggest() ?? "-", named(4.5, "x").shown())
print(inner(named(named(true, "in"), "out")).shown())
