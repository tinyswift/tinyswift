import Foundation
func make<T: ExpressibleByIntegerLiteral>(_ t: T.Type = T.self, _ v: T = 3) -> T { v }
let a: Double = make()
print(a, make(Int.self), make(Int.self, 4))
struct Box<U> { func get<T>(_ t: T.Type = T.self, or u: [U] = []) -> String { "\(t) \(u.count)" } }
print(Box<Int>().get(Int.self))
final class C { func r<T>(_ t: T.Type = T.self) -> T? { nil } }
let q: Int? = C().r()
print(q as Any)
struct Pool<Item: ExpressibleByIntegerLiteral> {
    var items: [Item]
    init(_ items: [Item] = [Item](), extra: Item = 7) { self.items = items + [extra] }
    mutating func add(_ x: Item = 9) { items.append(x) }
    static func empty(_ t: Item.Type = Item.self) -> Pool<Item> { Pool([], extra: 0) }
}
var p = Pool<Int>()
p.add(); p.add(1)
print(p.items, Pool<Double>.empty().items, Pool(extra: 2.5).items)
func load<T: Decodable>(_ text: String, as type: T.Type = T.self) throws -> T {
    guard text != "" else { throw Failure.empty }
    return try JSONDecoder().decode(type, from: Data(text.utf8))
}
enum Failure: Error { case empty }
let numbers: [Int] = try load("[1, 2]")
print(numbers, try load("[3]", as: [Double].self))
do { let n: Int = try load(""); print(n) } catch { print(error) }
func later<T>(_ v: T, _ t: T.Type = T.self) async -> String { "\(v) \(t)" }
print(await later(4))
func f<T>(_ v: T, _ t: T.Type = T.self) -> String { "\(v) \(t)" }
print(f(1), f("a", String.self))
func g<T>(_ v: T, or u: [T] = [T]()) -> Int { u.count }
print(g(1))
struct Holder<U> { func get(or u: [U] = [U]()) -> Int { u.count }
    func x<T>(_ v: T, or u: [T] = []) -> Int { u.count } }
print(Holder<Int>().get(), Holder<Int>().x("a"))
print(Double(integerLiteral: 3), Int(integerLiteral: 4), Double(floatLiteral: 2.5))
