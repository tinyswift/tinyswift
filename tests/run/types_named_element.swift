// Types with the names that the library's protocols have for theirs, and
// associated types that come from the value of a property.
struct Element {
    var symbol: String
    var count = 1
}

struct Index: Hashable {
    var at = 2
}

struct SubSequence {
    var all: [Element]
}

struct Flags: OptionSet {
    let rawValue: Int
    static let bold = Flags(rawValue: 1)
    static let wide = Flags(rawValue: 2)
}

var flags: Flags = .bold
flags.insert(.wide)
print(flags.contains(.wide), flags.rawValue, flags.subtracting(.bold).rawValue)

let water = [Element(symbol: "H", count: 2), Element(symbol: "O")]
print(water.map { $0.symbol }.joined(), water[0], type(of: water[1]))
print(SubSequence(all: water).all.dropFirst().first!.symbol, Index(), [Index(): 1][Index(at: 2)]!)
print("a b c".split(separator: " ").count, [3, 1, 2].sorted().reversed().first!, Set([1, 2]).union([3]).count)
print((1...4).lazy.filter { $0 % 2 == 0 }.map { $0 * 10 }.reduce(0, +), "abc".firstIndex(of: "b") == "abc".startIndex)

protocol Shelf {
    associatedtype Item
    var all: [Item] { get }
    var spare: Item? { get }
}

extension Shelf {
    var first: Item? { all.first }
    func has(_ fits: (Item) -> Bool) -> Bool { all.contains(where: fits) }
}

struct Numbers: Shelf {
    var all = [3, 4]
    var spare: Int?
}

struct Names: Shelf {
    let all = ["ann", "bob"]
    let spare = Optional("eve")
}

print(Numbers().first!, Numbers().has { $0 == 4 }, Names().first!.uppercased(), Names().spare!)

struct Chain: Sequence {
    typealias Element = Int
    func makeIterator() -> AnyIterator<Element> {
        var n = 0
        return AnyIterator {
            n += 1
            return n < 4 ? n : nil
        }
    }
    func doubled() -> [Element] { map { $0 * 2 } }
}

print(Chain().doubled(), Chain().reduce(0, +))
