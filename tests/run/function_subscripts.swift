// Static and generic subscripts, and default arguments in subscripts.
struct Settings {
    static var stored: [String: Int] = ["a": 1]
    static subscript(name: String) -> Int {
        get { stored[name] ?? 0 }
        set { stored[name] = newValue }
    }
    static subscript(row r: Int, column c: Int) -> Int { r * 10 + c }
    static func total() -> Int { Self["a"] + Settings["b"] }
}
Settings["b"] = 5
Settings["b"] += 2
print(Settings["a"], Settings["b"], Settings["c"], Settings[row: 3, column: 4], Settings.total())

enum Direction {
    case north, south
    static subscript(_ i: Int) -> Direction { i == 0 ? .north : .south }
}
print(Direction[0], Direction[1])
class Base { static subscript(i: Int) -> String { "base \(i)" } }
class Derived: Base {}
print(Derived[4])

struct Texts {
    var parts: [String] = []
    subscript(i: Int) -> String {
        get { parts[i] }
        set { parts[i] = newValue }
    }
    subscript<T: CustomStringConvertible>(shown x: T) -> String { "<\(x.description)>" }
    subscript<K, V>(key: K, or other: V) -> V where K: Equatable { key == key ? other : other }
    subscript(from i: Int, count n: Int = 2) -> [String] {
        get {
            var out: [String] = []
            for k in i..<(i + n) { out.append(parts[k]) }
            return out
        }
        set { for (k, s) in newValue.enumerated() { parts[i + k] = s } }
    }
}
var t = Texts(parts: ["a", "b", "c", "d"])
t[0] = "z"
print(t[0], t[shown: 5], t[shown: "x"], t["k", or: 2.5], t[from: 1], t[from: 0, count: 3])
t[from: 2] = ["y", "x"]
print(t.parts)

final class Registry {
    var values: [Int] = [0, 0, 0]
    subscript<I: BinaryInteger>(i: I) -> Int {
        get { values[Int(i)] }
        set { values[Int(i)] = newValue }
    }
}
let r = Registry()
r[UInt8(1)] = 4
r[2] += 3
print(r.values, r[Int16(1)])

protocol Keyed {
    static subscript(i: Int) -> Int { get }
    subscript<T: Equatable>(both a: T, b: T) -> Bool { get }
}
struct Table: Keyed {
    static subscript(i: Int) -> Int { i + 1 }
    subscript<T: Equatable>(both a: T, b: T) -> Bool { a == b }
}
func use<K: Keyed>(_ k: K) { print(K[4], k[both: 1, 1], k[both: "a", "b"]) }
use(Table())
struct Pair<A> {
    var a: A
    subscript<B>(with b: B) -> (A, B) { (a, b) }
    static subscript(n: Int) -> String { "\(A.self) \(n)" }
}
print(Pair(a: 1)[with: "x"])
typealias IntPair = Pair<Int>
print(IntPair[3])
let type = Settings.self
print(type["a"])

// Changes in place, which read and set the value once.
struct Point {
    var x = 1
    var xs = [1]
    mutating func up() { x += 1 }
}
struct Shared {
    static var p = Point()
    static var log: [String] = []
    static subscript(k: String) -> Point {
        get {
            log.append("get \(k)")
            return p
        }
        set {
            log.append("set \(k)")
            p = newValue
        }
    }
}
Shared["a"].x = 4
Shared["b"].up()
Shared["c"].xs.append(5)
print(Shared.p.x, Shared.p.xs, Shared.log)
final class Holder {
    var p = Point()
    subscript<T: CustomStringConvertible>(k: T) -> Point {
        get { p }
        set { p = newValue }
    }
}
struct Kept {
    var p = Point()
    subscript<T: CustomStringConvertible>(k: T, n: Int = 2) -> Point {
        get { p }
        set {
            p = newValue
            p.x += n
        }
    }
}
func add(_ x: inout [Int]) { x.append(9) }
let holder = Holder()
holder[1].x = 4
holder["b"].up()
add(&holder[2.5].xs)
var kept = Kept()
kept[1].x = 4
kept["b"].up()
kept[2.5, 3].xs.append(5)
add(&kept[1].xs)
print(holder.p.x, holder.p.xs, kept.p.x, kept.p.xs)
struct Counter {
    static var n = 1
    static subscript(k: Int) -> Int {
        get { n }
        set { n = newValue + k }
    }
}
func one() -> Int {
    print("one")
    return 1
}
Counter[one()] += 2
Counter[one() + 1] *= 3
Counter[4] -= 1
print(Counter.n)

// In extensions.
extension Array {
    subscript<I: BinaryInteger>(at i: I) -> Element {
        get { self[Int(i)] }
        set { self[Int(i)] = newValue }
    }
    subscript(wrapping i: Int, by n: Int = 1) -> Element { self[(i * n) % count] }
}
var numbers = [1, 2, 3]
numbers[at: UInt8(1)] = 5
numbers[at: UInt8(2)] += 5
numbers[0] = 9
print(numbers, numbers[wrapping: 5], numbers[wrapping: 5, by: 2])
extension Dictionary {
    subscript<T: CustomStringConvertible>(shown t: T) -> String { "\(count) \(t)" }
}
var ages = ["a": 1]
ages["b"] = 2
print(ages[shown: 3], ages["a"] ?? 0, ages["c", default: 4])
struct Token: ~Copyable {
    let n: Int
    subscript<T: BinaryInteger>(t: T) -> Int { n + Int(t) }
}
func read(_ t: borrowing Token) -> Int { t[UInt8(1)] }
let token = Token(n: 3)
print(read(token), token[2])
struct Box<T> {
    var t: T
    subscript(i: Int) -> Bool where T: Equatable { t == t }
}
print(Box(t: 1)[0])

// Through types as values, and with any number of arguments.
Counter.self[1] = 2
let counter = Counter.self
counter[2] = 5
counter[2] += 5
print(Counter.self[0], counter[1])
struct Lists {
    subscript(a: Int..., b b: Int = 0, c: Int...) -> String { "\(a) \(b) \(c)" }
    subscript(x x: String...) -> Int { x.count }
}
print(Lists()[1, 2, b: 2, 1], Lists()[1], Lists()[x: "a", "b"])
