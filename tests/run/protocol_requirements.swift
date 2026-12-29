// Protocols that say more about their associated types: `where`, primary
// associated types, defaults, type aliases, subscripts, generic methods.
protocol Shelf<Item> {
    associatedtype Item: Equatable
    associatedtype Key = Int
    typealias Entry = (Key, Item)
    var count: Int { get }
    subscript(at: Key) -> Item { get }
    func entry(_ k: Key) -> Entry
}

extension Shelf {
    typealias Two = (Item, Item)
    func twice(_ k: Key) -> Two { (self[k], self[k]) }
    func has(_ x: Item, at k: Key) -> Bool { self[k] == x }
}

protocol EditableShelf: Shelf where Key == Int {
    subscript(at: Int) -> Item { get set }
}

struct Row: Shelf {
    var items: [String]
    var count: Int { items.count }
    subscript(at: Int) -> String { items[at] }
    func entry(_ k: Int) -> (Int, String) { (k, items[k]) }
}

struct Named: Shelf {
    typealias Key = String
    var count: Int { 1 }
    subscript(at: String) -> Int { at.count }
    func entry(_ k: Key) -> Entry { (k, self[k]) }
}

struct Board<T: Equatable>: EditableShelf {
    var items: [T]
    var count: Int { items.count }
    subscript(at: Int) -> T {
        get { items[at] }
        set { items[at] = newValue }
    }
    func entry(_ k: Int) -> Entry { (k, items[k]) }
}

func first<S: Shelf<String>>(_ s: S) -> String where S.Key == Int {
    s.count == 0 ? "none" : s[0]
}

func total(_ s: some Shelf<Int>, _ keys: [String]) -> Int { s.count + keys.count }

func fill<S: EditableShelf>(_ s: inout S, _ x: S.Item) {
    for i in 0..<s.count {
        s[i] = x
    }
}

func makeShelf() -> some Shelf<String> { Row(items: ["made"]) }

let row = Row(items: ["a", "b"])
print(first(row), row.twice(1), row.entry(1), row.has("b", at: 1))
let named = Named()
print(named["four"], named.entry("xyz"), named.twice("no"), total(named, ["k"]))
var board = Board(items: [1, 2, 3])
fill(&board, 7)
print(board.items, board.entry(2).1, board.has(8, at: 0))
print(makeShelf().count)

// Associated types that are the same as others, or conform to more.
protocol Source {
    associatedtype Output
    associatedtype Next: Source where Next.Output == Output
    func value() -> Output
    func next() -> Next?
}

struct Down: Source {
    var n: Int
    func value() -> Int { n }
    func next() -> Down? { n == 0 ? nil : Down(n: n - 1) }
}

func collect<S: Source>(_ s: S) -> [S.Output] where S.Next == S {
    var out = [s.value()]
    var at = s.next()
    while let n = at {
        out.append(n.value())
        at = n.next()
    }
    return out
}
print(collect(Down(n: 3)))

protocol Pairing where Left == Right {
    associatedtype Left
    associatedtype Right: CustomStringConvertible
    var left: Left { get }
    var right: Right { get }
}
struct Both: Pairing {
    let left: Int
    let right: Int
}
func show<P: Pairing>(_ p: P) -> String { "\(p.left.description)|\(p.right)" }
print(show(Both(left: 1, right: 2)))

// Deeper requirements, and a parameter that is another's associated type.
protocol Wrapping {
    associatedtype Inside: Shelf
    var inside: Inside { get }
}
struct Box: Wrapping {
    var inside: Row
}
func open<W: Wrapping, T>(_ w: W) -> T where T == W.Inside.Item, W.Inside.Key == Int {
    w.inside[0]
}
func same<A, B>(_ a: A, _ b: B) -> Bool where A == B, B: Equatable { a == b }
print(open(Box(inside: row)), same(1, 1), same("a", "b"))

// Generic methods.
protocol Mapper {
    associatedtype In
    func map<T>(_ f: (In) -> T) -> [T]
    func pick<K: Hashable>(_ keys: [K: In], _ k: K) -> In?
}
struct Three: Mapper {
    func map<Result>(_ f: (Int) -> Result) -> [Result] { [f(1), f(2), f(3)] }
    func pick<Key: Hashable>(_ keys: [Key: Int], _ k: Key) -> Int? { keys[k] }
}
func strings<M: Mapper>(_ m: M) -> [String] where M.In == Int { m.map { "<\($0)>" } }
print(strings(Three()), Three().pick(["a": 4], "a") ?? 0)

protocol Holder: class {
    var held: Int { get nonmutating set }
}
final class Hand: Holder {
    var held = 0
}
func put<H: Holder>(_ h: H) { h.held = 5 }
let hand = Hand()
put(hand)
print(hand.held)
