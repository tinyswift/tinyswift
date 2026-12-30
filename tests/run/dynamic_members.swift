@dynamicMemberLookup
struct Bag {
    var values: [String: Int] = ["a": 1]
    var count: Int { return values.count }
    subscript(dynamicMember name: String) -> Int {
        get { return values[name] ?? 0 }
        set { values[name] = newValue }
    }
}
var bag = Bag()
print(bag.a, bag.b, bag.count)
bag.b = 5
bag.a += 2
print(bag.a, bag.b, bag.count)
struct Point { var x = 1; var y = 2; func sum() -> Int { return x + y } }
@dynamicMemberLookup
struct Boxed<T> {
    var value: T
    let tag: String
    subscript<V>(dynamicMember path: WritableKeyPath<T, V>) -> V {
        get { return value[keyPath: path] }
        set { value[keyPath: path] = newValue }
    }
}
var b = Boxed(value: Point(), tag: "t")
b.x = 10
print(b.x + b.y, b.tag, b.value.sum())
@dynamicMemberLookup
final class Ref {
    let p = Point(x: 7, y: 8)
    subscript<V>(dynamicMember path: KeyPath<Point, V>) -> V { return p[keyPath: path] }
    subscript(dynamicMember name: String) -> String { return "<" + name + ">" }
}
let r = Ref()
print(r.x, r.nothing)
@dynamicMemberLookup
struct Calls { subscript(dynamicMember name: String) -> (Int) -> String { return { n in name + String(n) } } }
print(Calls().hello(3))
struct Line { var from = Point(); var to = Point(x: 5, y: 6) }
@dynamicMemberLookup
struct Lens<T> {
    var value: T
    subscript<V>(dynamicMember path: WritableKeyPath<T, V>) -> Lens<V> {
        get { return Lens<V>(value: value[keyPath: path]) }
        set { value[keyPath: path] = newValue.value }
    }
}
let lens = Lens(value: Line())
print(lens.to.x.value, lens.from.y.value)
@dynamicMemberLookup
enum JSON {
    case number(Int)
    case object([String: JSON])
    subscript(dynamicMember name: String) -> JSON? {
        if case .object(let all) = self { return all[name] }
        return nil
    }
    var text: String {
        switch self {
        case .number(let n): return String(n)
        case .object(let all): return "\(all.count) fields"
        }
    }
}
let json = JSON.object(["a": .object(["b": .number(7)]), "c": .number(1)])
print(json.text, json.a?.text ?? "none", json.a?.b?.text ?? "none", json.z?.b?.text ?? "none")
@dynamicMemberLookup
struct Settings {
    var all: [String: Int] = [:]
    subscript(dynamicMember name: String) -> Int {
        get { return all[name, default: 0] }
        set { all[name] = newValue }
    }
    func total() -> Int { return self.width + self.height }
    mutating func grow() { self.width += 1 }
}
func double(_ x: inout Int) { x *= 2 }
var settings = Settings()
settings.width = 3
settings.height = 4
double(&settings.width)
settings.grow()
print(settings.width, settings.total(), settings.all.count)
@dynamicMemberLookup
protocol Named {
    subscript(dynamicMember name: String) -> String { get }
}
struct Echo: Named {
    subscript(dynamicMember name: String) -> String { return name + "!" }
}
func hello<T: Named>(_ t: T) -> String { return t.hello }
print(hello(Echo()), Echo().bye)
let any: any Named = Echo()
print(any.thing)
@dynamicMemberLookup
class Lengths {
    subscript(dynamicMember name: String) -> Int { return name.count }
}
final class Derived: Lengths { let own = 1 }
let derived = Derived()
print(derived.own, derived.four, [derived].map { $0.seventh })
