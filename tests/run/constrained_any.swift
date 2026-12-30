// `any Store<Int>`: a value of some type whose associated types are known,
// so members that mention them can be used.
protocol Store<Item> {
    associatedtype Item
    var first: Item { get }
    var all: [Item] { get }
    func get(_ i: Int) -> Item
    mutating func put(_ x: Item)
    func has(_ x: Item) -> Bool
}
extension Store {
    var count: Int { all.count }
    func pair() -> (Item, Item) { (first, first) }
}
struct List<T: Equatable>: Store {
    var all: [T]
    var first: T { all[0] }
    func get(_ i: Int) -> T { all[i] }
    mutating func put(_ x: T) { all.append(x) }
    func has(_ x: T) -> Bool { all.contains(x) }
}
struct One: Store {
    var first: Int
    var all: [Int] { [first] }
    func get(_ i: Int) -> Int { first }
    mutating func put(_ x: Int) { first = x }
    func has(_ x: Int) -> Bool { x == first }
}
var s: any Store<Int> = List(all: [1, 2, 3])
print(s.first + s.get(1), s.has(3), s.count, s.all)
s.put(9)
print(s.all, s.pair())
s = One(first: 5)
s.put(6)
print(s.first * 2, s.has(6))
let stores: [any Store<Int>] = [One(first: 1), List(all: [4, 5])]
print(stores.map { $0.first }.reduce(0, +))
func total(_ s: any Store<Int>) -> Int { s.all.reduce(0, +) }
print(total(List(all: [1, 2])), total(s))
struct Box<T> { var store: any Store<T>; func top() -> T { store.first } }
print(Box(store: List(all: ["a", "b"])).top() + "!")
let plain: any Store = s
print(plain.count, plain.first)
let x: Any = One(first: 3)
if let t = x as? any Store<Int> { print("ints", t.first) }
if let t = x as? any Store<String> { print("strings", t.first) } else { print("no strings") }
func open<S: Store>(_ s: S) -> S.Item { s.first }
print(open(One(first: 2)))
