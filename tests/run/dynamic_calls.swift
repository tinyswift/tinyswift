// `x(1, 2)` for a value whose type is marked `@dynamicCallable`.
@dynamicCallable
struct Sum {
    var start = 0
    func dynamicallyCall(withArguments numbers: [Int]) -> Int {
        return numbers.reduce(start, +)
    }
}
let sum = Sum(start: 10)
print(sum(), sum(1), sum(1, 2, 3))

@dynamicCallable
struct Report {
    let name: String
    @discardableResult
    func dynamicallyCall(withKeywordArguments all: KeyValuePairs<String, Double>) -> Int {
        var text = name
        for (key, value) in all {
            text += " " + (key.isEmpty ? "_" : key) + "=\(value)"
        }
        print(text)
        return all.count
    }
}
let report = Report(name: "size")
report()
report(1, 2.5)
print(report(width: 1, 2, height: 3.5))

@dynamicCallable
class Both {
    func dynamicallyCall(withArguments all: [String]) throws -> String {
        return "list \(all)"
    }
    func dynamicallyCall(withKeywordArguments all: [String: Int]) -> String {
        return "keys \(all.count)"
    }
}
class Derived: Both {
    override func dynamicallyCall(withArguments all: [String]) throws -> String {
        return "derived \(all.count)"
    }
}
let both = Both(), derived = Derived()
print(try both("a", "b"), both(a: 1, b: 2), (try? derived("x")) ?? "none", derived(z: 1))

@dynamicCallable
protocol Asks {
    func dynamicallyCall(withArguments all: [Int]) -> Int
}
struct Counts: Asks {
    func dynamicallyCall(withArguments all: [Int]) -> Int { return all.count }
}
func ask(_ a: any Asks) -> Int { return a(5, 6) }
func askAny<T: Asks>(_ a: T) -> Int { return a(5, 6, 7) }
print(ask(Counts()), askAny(Counts()), Counts()(1))

@dynamicCallable
enum Operation<T: Numeric> {
    case add, multiply
    func dynamicallyCall(withArguments all: [T]) -> T {
        switch self {
        case .add: return all[0] + all[1]
        case .multiply: return all[0] * all[1]
        }
    }
}
let all: [Operation<Int>] = [.add, .multiply]
for f in all { print(f(3, 4)) }
struct Holder { let sum = Sum(), scale = Operation<Double>.multiply }
print(Holder().sum(2, 3), Holder().scale(1.5, 2))
// A function that a call gives.
@dynamicCallable
struct Adder {
    func dynamicallyCall(withArguments all: [Int]) -> (Int) -> Int { return { x in x + all.count } }
}
print(Adder()(1, 2)(40))
