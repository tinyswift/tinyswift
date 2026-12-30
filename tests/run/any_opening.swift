// What an `any P` does with the value it holds: changing it, requirements
// with `Self` and associated types, and calls of generic functions.
protocol Stack {
    associatedtype Item: CustomStringConvertible
    var count: Int { get }
    var name: String { get set }
    var top: Item? { get }
    mutating func pop() -> Item?
    mutating func grow(by n: Int) throws -> Int
    func copied() -> Self
    subscript(i: Int) -> String { get }
}
struct Failure: Error { let n: Int }
struct Ints: Stack {
    var items = [1, 2, 3]
    var name = "ints"
    var count: Int { items.count }
    var top: Int? { items.last }
    mutating func pop() -> Int? { items.popLast() }
    mutating func grow(by n: Int) throws -> Int {
        if n < 0 { throw Failure(n: n) }
        for k in 0..<n { items.append(k) }
        return count
    }
    func copied() -> Ints { self }
    subscript(i: Int) -> String { "#\(items[i])" }
}
final class Words: Stack {
    var items = ["a", "b"]
    var name = "words"
    var count: Int { items.count }
    var top: String? { items.last }
    func pop() -> String? { items.popLast() }
    func grow(by n: Int) throws -> Int {
        items.append("n\(n)")
        return count
    }
    func copied() -> Self { self }
    subscript(i: Int) -> String { items[i] }
}
extension Stack {
    mutating func drain() -> Int {
        var n = 0
        while pop() != nil { n += 1 }
        return n
    }
    func isLike(_ n: Int) -> Bool { count == n }
}
func sizes<S: Stack>(_ s: S, _ extra: Int) -> Int { s.count + extra }
func emptied<S: Stack>(_ s: inout S) -> S? { _ = s.drain(); return s.count == 0 ? s : nil }
func described(_ s: some Stack) -> String { "\(s.name) \(s.count)" }

var one: any Stack = Ints()
let old = one
one.name += "!"
print(one.pop()?.description ?? "none", one.count, old.count, one.name, old.name)
print(try one.grow(by: 2), one[0], one.top?.description ?? "none")
do { _ = try one.grow(by: -4) } catch let f as Failure { print("failed", f.n) }
var all: [any Stack] = [one, Words(), Ints()]
for i in all.indices {
    all[i].name = "s\(i)"
    let it = all[i]
    print(all[i].isLike(2), sizes(it, 10), described(it), all[i].copied().name)
}
print(all[1].drain(), all[1].count, all[0].drain(), one.count)
let left = emptied(&all[2])
print(left?.name ?? "none", all[2].count)
struct Shelf {
    var stack: any Stack
    var names: [String: any Stack] = [:]
    mutating func take() -> String { stack.pop()?.description ?? "none" }
}
var shelf = Shelf(stack: Ints())
print(shelf.take(), shelf.stack.count)
shelf.stack.name = "top"
shelf.names["w"] = shelf.stack
print(shelf.names["w"]?.name ?? "", shelf.names["w"]?.pop()?.description ?? "")

// It is changed in place.
protocol Counter { mutating func add(_ n: Int); var total: Int { get } }
struct Many: Counter {
    var xs: [Int] = []
    mutating func add(_ n: Int) { xs.append(n) }
    var total: Int { xs.count }
}
var counter: any Counter = Many()
for i in 0..<50_000 { counter.add(i) }
print(counter.total)

protocol Shape { init(size: Int); var size: Int { get }; static var kind: String { get }; func scaled() -> Self }
extension Shape { func twice() -> Self { scaled().scaled() } }
struct Square: Shape { let size: Int; static var kind: String { "square" }; func scaled() -> Square { Square(size: size * 2) } }
struct Circle: Shape { let size: Int; static var kind: String { "circle" }; func scaled() -> Circle { Circle(size: size + 1) } }
func kind<S: Shape>(of s: S) -> String { S.kind }
struct Printer { let mark: String; func show<S: Shape>(_ s: S) -> String { "\(mark)\(S.kind)\(s.size)" } }
for s in [Square(size: 2), Circle(size: 5)] as [any Shape] {
    print(kind(of: s), s.twice().size, Printer(mark: "*").show(s))
}
