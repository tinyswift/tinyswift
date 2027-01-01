// Built-in types that meet the requirements of a program's protocols by
// themselves.
protocol Ring {
    static var zero: Self { get }
    init(_ value: Int)
    static func + (a: Self, b: Self) -> Self
    static func * (a: Self, b: Self) -> Self
    static func += (a: inout Self, b: Self)
    static prefix func - (a: Self) -> Self
}
extension Int: Ring {}
extension Double: Ring {}
extension Float: Ring {}
func dot<T: Ring>(_ a: [T], _ b: [T]) -> T {
    var sum = T.zero
    for i in 0..<a.count {
        sum += a[i] * b[i]
    }
    return -(sum + T(1))
}
print(dot([1, 2, 3], [4, 5, 6]), dot([0.5], [3.0]), dot([Float(2)], [Float(2)]))

protocol Container {
    associatedtype Item
    init()
    mutating func append(_ item: Item)
    var count: Int { get }
    subscript(i: Int) -> Item { get }
}
extension Array: Container {}
struct Stack<Element>: Container {
    var items: [Element] = []
    mutating func append(_ item: Element) { items.append(item) }
    var count: Int { items.count }
    subscript(i: Int) -> Element { items[i] }
}
func copied<A: Container, B: Container>(_ a: A, as type: B.Type) -> B where A.Item == B.Item {
    var b = B()
    for i in 0..<a.count {
        b.append(a[i])
    }
    return b
}
var words = Stack<String>()
words.append("a")
words.append("b")
print(copied(words, as: [String].self), copied([1, 2, 3], as: Stack<Int>.self).count)

protocol Limited: Comparable {
    static var min: Self { get }
    static var max: Self { get }
}
extension Int8: Limited {}
extension UInt16: Limited {}
func limits<T: Limited>(_ t: T.Type) -> String { "\(t.min)...\(t.max)" }
print(limits(Int8.self), limits(UInt16.self))

protocol Joins { static func + (a: Self, b: Self) -> Self }
extension String: Joins {}
func twice<T: Joins>(_ x: T) -> T { x + x }
print(twice("ab"))

protocol Rooted { func squareRoot() -> Self; var isNaN: Bool { get } }
extension Double: Rooted {}
let rooted: any Rooted = 9.0
print(rooted.squareRoot(), rooted.isNaN)

protocol Starting { init() }
extension Int: Starting {}
extension String: Starting {}
extension Bool: Starting {}
func made<T: Starting>() -> T { T() }
let n: Int = made()
let s: String = made()
let b: Bool = made()
print(n, s.isEmpty, b)
