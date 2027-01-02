// Generic methods in extensions of protocols whose own requirements name
// associated types, also those of an inherited protocol.
protocol Shelf<Item> {
    associatedtype Item
    var items: [Item] { get set }
    init()
}

protocol Library: Shelf {
    associatedtype Key: Hashable
    func key(_ i: Item) -> Key
}

extension Shelf {
    init(of xs: some Sequence<Item>) {
        self.init()
        add(all: xs)
    }

    mutating func add<S: Sequence>(all xs: S) where S.Element == Item {
        for x in xs {
            items.append(x)
        }
    }

    static func + (a: Self, b: some Collection<Item>) -> Self {
        Self(of: a.items + Array(b))
    }
}

extension Library {
    func table<S: Sequence>(with more: S) -> [Key: Item] where S.Element == Item {
        var out: [Key: Item] = [:]
        for x in items + Array(more) {
            out[key(x)] = x
        }
        return out
    }
}

struct Plain<Item>: Shelf {
    var items: [Item] = []
}

struct Words: Library {
    var items: [String] = []
    func key(_ i: String) -> Int { i.count }
}

extension Plain: ExpressibleByArrayLiteral {
    init(arrayLiteral e: Item...) {
        self.init(of: e)
    }
}

var p: Plain = [3, 1]
p.add(all: [4, 5].lazy.filter { $0 > 4 })
print(p.items, (p + [7]).items)
print(Plain(of: "hey").items)
print([p, [1], p].map(\.items.count))
let w = Words(of: ["a", "bcd"])
print(w.table(with: ["xyz", "no"]).sorted { $0.key < $1.key }.map(\.value))
