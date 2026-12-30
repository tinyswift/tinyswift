// `callAsFunction`: values that are called like functions.
struct Adder {
    let base: Int
    func callAsFunction(_ x: Int) -> Int { base + x }
    func callAsFunction(twice x: Int) -> Int { base + 2 * x }
    func callAsFunction<T>(show t: T) -> String { "\(t) + \(base)" }
}

struct Counter {
    var n = 0
    mutating func callAsFunction() -> Int {
        n += 1
        return n
    }
}

final class Greeter {
    let name: String
    init(_ name: String) { self.name = name }
    func callAsFunction(_ greeting: String = "Hello") async throws -> String { "\(greeting), \(name)" }
}

protocol Rule { func callAsFunction(_ x: Int) -> Bool }
struct Even: Rule { func callAsFunction(_ x: Int) -> Bool { x % 2 == 0 } }
struct Over: Rule {
    let limit: Int
    func callAsFunction(_ x: Int) -> Bool { x > limit }
}

func count<R: Rule>(_ xs: [Int], _ rule: R) -> Int {
    var n = 0
    for x in xs where rule(x) { n += 1 }
    return n
}

struct Holder {
    let add = Adder(base: 100)
    let plain: (Int) -> Int = { $0 * 2 }
    var count = Counter()
    func run() -> Int { add(1) + self.add(2) + plain(3) }
    mutating func next() -> Int { count() }
}

let add = Adder(base: 10)
print(add(1), add(twice: 2), add(show: "x"), Adder(base: 1)(2), [add][0](5))
var c = Counter()
print(c(), c(), c.n)
let greet = Greeter("Ann")
print(try await greet(), try await greet("Bye"))
print(count([1, 2, 3, 4], Even()), count([1, 2, 3, 4], Over(limit: 1)))
let rules: [any Rule] = [Even(), Over(limit: 5)]
print(rules.map { $0(6) }, rules[1](2))
var h = Holder()
print(h.run(), h.add(7), h.next(), h.next())
