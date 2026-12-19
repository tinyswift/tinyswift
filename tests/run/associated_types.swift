protocol Container {
    associatedtype Item
    var count: Int { get }
    mutating func append(_ item: Item)
    func item(at index: Int) -> Item
}

struct IntStack: Container {
    var items: [Int] = []
    var count: Int { items.count }
    mutating func append(_ item: Int) { items.append(item) }
    func item(at index: Int) -> Int { items[index] }
}

struct Stack<Element>: Container {
    var items: [Element] = []
    var count: Int { items.count }
    mutating func append(_ item: Element) { items.append(item) }
    func item(at index: Int) -> Element { items[index] }
    mutating func pop() -> Element? { items.popLast() }
}

struct Names: Container {
    typealias Item = String
    var storage: [String] = []
    var count: Int { storage.count }
    mutating func append(_ item: Item) { storage.append(item) }
    func item(at index: Int) -> Item { storage[index] }
}

protocol Producer {
    associatedtype Output: CustomStringConvertible
    func produce() -> Output
}

struct Temperature: CustomStringConvertible {
    let degrees: Int
    var description: String { "\(degrees)°" }
}

struct Thermometer: Producer {
    func produce() -> Temperature { Temperature(degrees: 21) }
}

func filled<C: Container>(_ c: C, with values: [C.Item]) -> C {
    var c = c
    for v in values {
        c.append(v)
    }
    return c
}

func last<C: Container>(_ c: C) -> C.Item? {
    if c.count == 0 {
        return nil
    }
    return c.item(at: c.count - 1)
}

func allEqual<C1: Container, C2: Container>(_ a: C1, _ b: C2) -> Bool where C1.Item == C2.Item, C1.Item: Equatable {
    if a.count != b.count {
        return false
    }
    for i in 0..<a.count {
        if a.item(at: i) != b.item(at: i) {
            return false
        }
    }
    return true
}

func sum<C: Container>(_ c: C) -> Int where C.Item == Int {
    var total = 0
    for i in 0..<c.count {
        total += c.item(at: i)
    }
    return total
}

func report<P: Producer>(_ p: P) -> String {
    let value: P.Output = p.produce()
    return "produced \(value.description)"
}

let ints = filled(IntStack(), with: [1, 2, 3])
var stack = filled(Stack<Int>(), with: [1, 2, 3])
print(sum(ints), sum(stack), allEqual(ints, stack))
stack.append(4)
print(allEqual(ints, stack), last(stack) ?? -1)
let names = filled(Names(), with: ["a", "b"])
let lastName: String? = last(names)
print(names.count, lastName ?? "none")
var words = Stack<String>()
print(last(words) == nil)
words.append("hi")
print(allEqual(names, words), words.pop() ?? "")
print(report(Thermometer()))
let n: Names.Item = "typed"
print(n)

extension Container {
    var isEmpty: Bool { count == 0 }
    func firstItem() -> Item? {
        if isEmpty {
            return nil
        }
        return item(at: 0)
    }
}
print(ints.isEmpty, ints.firstItem() ?? 0, names.firstItem() ?? "")
let empty = Stack<Double>()
print(empty.isEmpty, empty.firstItem() == nil)
