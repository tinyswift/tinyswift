// Generic functions in functions that use the variables around them.
protocol Shape {
    var name: String { get }
}
struct Circle: Shape {
    let name = "circle"
}
struct Square: Shape {
    let name = "square"
}
func list(_ shapes: [any Shape], end: String) -> [String] {
    var out: [String] = []
    let start = "<"
    func open<S: Shape>(_ s: S) {
        out.append(start + s.name + end)
        note("\(S.self)")
    }
    func note<T>(_ t: T) { out.append("\(t)\(end)") }
    for s in shapes { open(s) }
    return out
}
print(list([Circle(), Square()], end: ">"))

func total() -> Int {
    var total = 0
    let k = 2
    func add<T: BinaryInteger>(_ x: T, times: Int = 1) { total += Int(x) * k * times }
    add(1)
    add(UInt8(2), times: 3)
    func twice<T: BinaryInteger>(_ x: T) {
        add(x)
        add(x)
    }
    twice(5)
    func apply<T>(_ x: T, _ g: (T) -> Int) -> Int { return g(x) + k }
    return total + apply("abc") { $0.count }
}
print(total(), "\(total())")

func count(_ n: inout Int) {
    func more<T: BinaryInteger>(_ by: T) { n += Int(by) }
    more(3)
    more(Int8(4))
}
var n = 1
count(&n)
print(n)

final class Bag {
    private var items: [String] = []
    func add(_ xs: [any Shape]) -> Int {
        func put(_ s: some Shape) { self.items.append(s.name) }
        xs.forEach { put($0) }
        return items.count
    }
    func show<T: Shape>(_ last: T) { print(items.joined(separator: " "), last.name) }
}
let bag = Bag()
print(bag.add([Circle(), Square()]))
bag.show(Circle())

struct Numbers {
    var all = [1, 2]
    mutating func grow() {
        func put<T: BinaryInteger>(_ t: T) { all.append(Int(t)) }
        put(3)
        put(UInt8(4))
    }
    func sum() -> Int {
        func plus<T: BinaryInteger>(_ t: T) -> Int {
            let all = self.all.reduce(0, +)
            return all + Int(t) + first()
        }
        return plus(1)
    }
    func first() -> Int { return all[0] }
}
var numbers = Numbers()
numbers.grow()
print(numbers.all, numbers.sum())

func parse(_ text: String) throws -> [Int] {
    struct Bad: Error {
        var text: String
    }
    var found: [Int] = []
    func read<S: StringProtocol>(_ s: S) throws {
        guard let n = Int(s) else { throw Bad(text: text) }
        found.append(n)
    }
    for part in text.split(separator: ",") { try read(part) }
    try read("7")
    return found
}
print(try parse("1,22"), (try? parse("1,x")) == nil)
