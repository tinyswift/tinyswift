// Types as values.
protocol Named {
    static var name: String { get }
    init()
    static func make(_ n: Int) -> Self
}
struct A: Named, Equatable {
    var n = 1
    static var name: String { "A" }
    init() {}
    init(n: Int) { self.n = n }
    static func make(_ n: Int) -> A { A(n: n) }
}
final class B: Named {
    static var name: String { "B" }
    static let count = 3
    var n = 5
    init() {}
    static func make(_ n: Int) -> B {
        let b = B()
        b.n = n
        return b
    }
}
func create<T: Named>(_ type: T.Type) -> T {
    print("creating a", type.name)
    return type.init()
}
func several<T: Named>(_ type: T.Type = T.self, count: Int) -> [T] {
    var all: [T] = []
    for i in 0..<count { all.append(type.make(i)) }
    return all
}
print(create(A.self).n, create(B.self).n)
print(several(A.self, count: 2).map { $0.n }, several(B.self, count: 3).map { $0.n })

// Names.
struct Box<T> {
    enum Kind { case one }
    var value: T
    static var type: T.Type { T.self }
    var held: T.Type { T.self }
}
enum Outer { struct Inner {} }
print(Int.self, String.self, Bool.self, [Int].self, [String: Double].self)
print(Box<Int>.self, Box<[A]>.self, Outer.Inner.self, (Int, String).self)
print(Int?.self, Optional<A>.self, UInt8.self, Character.self)
print("\(Box<Int>.type) \(Box(value: "a").held)", String(describing: A.self))

// Comparing them.
func isInt<T>(_: T.Type) -> Bool { T.self == Int.self }
func size<T>(_ type: T.Type) -> Int {
    if type == Int.self { return 8 }
    if T.self != UInt8.self { return 0 }
    return 1
}
print(isInt(Int.self), isInt(String.self), size(Int.self), size(UInt8.self), size(A.self))

// The type of a value.
let x = 3, words = ["a"]
print(type(of: x), type(of: words), type(of: 2.5), type(of: A()), type(of: B()))
print(type(of: A()) == A.self, type(of: A()).name, type(of: x).max)
func describe<T>(_ v: T) -> String { "a value of type \(type(of: v))" }
print(describe(1), describe([A()].count), describe("s"))
var counter = 0
func next() -> Int { counter += 1; return counter }
print(type(of: next()), counter)

// Stored, and as constants.
struct Maker<T: Named> {
    let type: T.Type
    func make() -> T { type.make(9) }
}
print(Maker(type: A.self).make().n, Maker<B>(type: B.self).make().n)
let k = B.self
print(k.count, k.name, k.init().n)
let int: Int.Type = Int.self
print(int.max, int == Int.self, int.init("12") ?? 0)
print(x.self, "s".self, A().self.n)
extension Array where Element: Named {
    static func filled(_ n: Int, with type: Element.Type) -> [Element] { several(type, count: n) }
}
print([A].filled(2, with: A.self).count)
func same<T>(_ a: T.Type, _ b: T.Type) -> String { "same" }
print(same(Int.self, Int.self))
