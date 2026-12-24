// Generic methods: instance and static methods of structs, enums and
// generic types, instantiated per call like generic functions.
struct Box {
    var items: [Int] = []
    func get<T>(_ x: T) -> T {
        return x
    }
    func pair<A, B>(_ a: A, _ b: B) -> (A, B) {
        return (a, b)
    }
    func mapped<U>(_ f: (Int) -> U) -> [U] {
        var out: [U] = []
        for i in items {
            out.append(f(i))
        }
        return out
    }
    mutating func add<T: Equatable>(_ v: T, _ w: T) {
        items.append(v == w ? 1 : 0)
    }
    static func make<T>(_ v: T, count: Int) -> [T] {
        return Array(repeating: v, count: count)
    }
}
enum Shape {
    case circle(Double)
    func describe<T: CustomStringConvertible>(with tag: T) -> String {
        return "\(tag): \(self)"
    }
}
struct Stack<Element> {
    var items: [Element] = []
    mutating func push(_ e: Element) {
        items.append(e)
    }
    func map<U>(_ f: (Element) -> U) -> Stack<U> {
        var s = Stack<U>()
        for e in items {
            s.push(f(e))
        }
        return s
    }
    func firstOr<D>(_ d: D, _ f: (Element) -> D) -> D {
        if let x = items.first {
            return f(x)
        }
        return d
    }
}
var b = Box(items: [1, 2, 3])
print(b.get(5), b.get("x"), b.pair(1, true))
print(b.mapped { "n\($0)" }, b.mapped { Double($0) / 2 })
b.add(Int8(4), 4)
print(b.items, Box.make("ab", count: 2))
print(Shape.circle(1.5).describe(with: 7))
var s = Stack<Int>()
s.push(3)
s.push(4)
let t = s.map { "<\($0)>" }
print(t.items, s.map { $0 * 2 }.items, s.firstOr(0) { $0 + 100 }, Stack<String>().firstOr("none") { $0 })
struct Point {
    let x: Int
    func pick<T>(_ a: T, _ b: T) -> T {
        return x > 0 ? a : b
    }
    func both<T>(_ v: T) -> [T] {
        return [pick(v, v), self.pick(v, v)]
    }
    static func origin<T>(tag: T) -> (Point, T) {
        return (Point(x: 0), tag)
    }
    static func tagged() -> String {
        return "\(origin(tag: "o").1)"
    }
}
print(Point(x: 1).pick("yes", "no"), Point(x: 0).pick(1, 2), Point(x: 1).both(2.5), Point.tagged())
