// Extensions of `Optional`, `Dictionary` and `Set`, and protocols that
// extensions make the generic built-in types conform to.
extension Optional {
    var isMissing: Bool { return self == nil }
    var list: [Wrapped] {
        switch self {
        case .some(let x): return [x]
        case .none: return []
        }
    }
    func or(_ other: Wrapped) -> Wrapped { return self ?? other }
    func then<U>(_ f: (Wrapped) -> U) -> U? {
        if let x = self { return f(x) }
        return nil
    }
    func kept(_ f: (Wrapped) -> Bool) -> Wrapped? {
        if let x = self, f(x) { return x }
        return nil
    }
    func required() throws -> Wrapped {
        guard let x = self else { throw ["nothing", "here"] }
        return x
    }
    mutating func clear() { self = nil }
}

extension Dictionary {
    var pairs: Int { return count * 2 }
    func has(_ key: Key) -> Bool { return self[key] != nil }
    func get(_ key: Key, _ other: Value) -> Value { return self[key] ?? other }
    func inverted<K: Hashable>(_ f: (Value) -> K) -> [K: Key] {
        var out: [K: Key] = [:]
        for (k, v) in self { out[f(v)] = k }
        return out
    }
    mutating func add(_ other: [Key: Value]) {
        for (k, v) in other { self[k] = v }
    }
    mutating func change(_ key: Key, _ f: (Value?) -> Value) { self[key] = f(self[key]) }
}

extension Set {
    func plus(_ x: Element) -> Set<Element> {
        var s = self
        s.insert(x)
        return s
    }
}

extension Array: Error {}

var number: Int? = 3
print(number.isMissing, number.or(5), number.then { $0 + 1 }!, number.list, number.kept { $0 > 7 } == nil)
number.clear()
print(number.isMissing, number.or(5), number.list)
let word: String? = "x"
print(word.or("y"), word.list, word.then { $0.count }.or(0), word.kept { $0 == "x" }!)
do {
    print(try word.required())
    print(try number.required())
} catch {
    print("caught", error)
}
do {
    print(try number.required())
} catch let parts as [String] {
    print("caught", parts.count)
} catch {
    print("other")
}

var ages = ["a": 1]
print(ages.pairs, ages.has("a"), ages.has("b"), ages.get("q", 7), ages.inverted { $0 + 1 }[2]!)
ages.add(["b": 2])
ages.change("b") { ($0 ?? 0) + 10 }
ages.change("c") { ($0 ?? 0) + 10 }
print(ages.count, ages["b"]!, ages["c"]!)
print(["k": [1, 2]]["k"].or([]), Set([1, 2]).plus(3).count)

final class Cell {
    var items: [Int]? = nil
    var next: Cell? = nil
}
let cell = Cell()
print(cell.items.isMissing, cell.next.isMissing)
cell.items = [1]
print(cell.items.or([]), cell.items.isMissing)
cell.items.clear()
print(cell.items.isMissing)

protocol Sized {
    var size: Int { get }
    func label() -> String
}
extension Sized {
    func twice() -> Int { return size * 2 }
}
extension Array: Sized {
    var size: Int { return count }
    func label() -> String { return "Array" }
}
extension Dictionary: Sized {
    var size: Int { return count }
    func label() -> String { return "Dictionary" }
}
extension Optional: Sized {
    var size: Int { return self == nil ? 0 : 1 }
    func label() -> String { return "Optional" }
}
extension Int: Sized {
    var size: Int { return self }
    func label() -> String { return "Int" }
}
func summary<T: Sized>(_ x: T) -> String { return "\(x.label()) \(x.size) \(x.twice())" }
print(summary([1, 2]), summary(["a": 1]), summary(["x"]), summary(4), summary(word), summary(number))

let all: [any Sized] = [[1, 2, 3], ["a": 2.5], 7, ["s", "t"]]
for x in all {
    print(x.label(), x.size, x.twice(), x)
    if let ints = x as? [Int] { print("ints", ints.second()) }
    if x is [String] { print("strings") }
}

extension Array {
    func second() -> Element { return self[1] }
}

// What the types can do by themselves meets the requirements.
protocol Counted {
    var count: Int { get }
    var isEmpty: Bool { get }
}
extension Array: Counted {}
extension Dictionary: Counted {}
extension String: Counted {}
let counted: [any Counted] = [[1], [2: 3], "hey", [String]()]
for c in counted { print(c.count, c.isEmpty) }

protocol Stack {
    associatedtype Item
    var top: Item? { get }
    mutating func push(_ x: Item)
}
extension Array: Stack {
    var top: Element? { return last }
    mutating func push(_ x: Element) { append(x) }
}
func pushed<S: Stack>(_ s: S, _ x: S.Item) -> S {
    var copy = s
    copy.push(x)
    return copy
}
print(pushed([1], 2), pushed(["a"], "b").top!, [1, 2].description)
