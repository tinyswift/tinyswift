// Casts of values whose type only the instance of a generic function says,
// and of others that are no objects.
protocol Shape { var area: Double { get } }
struct Square: Shape { var side = 2.0; var area: Double { side * side } }
struct Point { var x = 1 }
enum Color { case red, green }
class Animal { func name() -> String { return "animal" } }
class Dog: Animal { override func name() -> String { return "dog" } }
class Rock {}

func describe<T>(_ x: T) -> String {
    if let n = x as? Int { return "int \(n + 1)" }
    if let s = x as? String { return "string of \(s.count)" }
    if let s = x as? any Shape { return "shape \(s.area)" }
    if let a = x as? Animal { return a.name() }
    if let all = x as? [Int] { return "\(all.count) ints" }
    if x is Color { return "color" }
    return "other"
}
print(describe(4), describe("four"), describe(Square()), describe(Point()))
print(describe(Dog()), describe(Rock()), describe([1, 2]), describe(Color.red), describe(2.5))

func kind<T>(_ x: T) -> String {
    switch x {
    case let n as Int where n > 9: return "big \(n)"
    case is Int: return "int"
    case let p as Point: return "point \(p.x)"
    case let a as Animal: return a.name()
    default: return "none"
    }
}
print(kind(3), kind(10), kind(Point(x: 7)), kind(Animal()), kind(Rock()), kind("s"))

func make<T>(_ type: T.Type) -> T? {
    if type == Int.self { return 42 as? T }
    return "text" as? T
}
print(make(Int.self) ?? 0, make(String.self) ?? "", make(Bool.self) == nil)

func forced<T, U>(_ x: T, to: U.Type) -> U { return x as! U }
print(forced(5, to: Int.self) + 1, forced(Dog(), to: Animal.self).name())

struct Box<Element> {
    var items: [Element]
    func total() -> Int {
        var sum = 0
        for case let n as Int in items { sum += n }
        return sum
    }
    func first<T>(as type: T.Type) -> T? { return items.first as? T }
}
print(Box(items: [1, 2, 3]).total(), Box(items: ["a"]).total())
print(Box(items: [1]).first(as: Int.self) ?? 0, Box(items: ["a"]).first(as: Int.self) == nil)
func held<T>(_ x: T?) -> String {
    if case let n as Int = x { return "holds \(n)" }
    return x is String ? "holds text" : "nothing"
}
print(held(5), held("a"), held(nil as Int?), held(2.5))
