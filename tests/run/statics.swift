// Static stored properties are initialized lazily, on first use.
func trace(_ s: String, _ v: Int) -> Int {
    print("init \(s)")
    return v
}

struct Counter {
    static var count = trace("Counter.count", 10)
    static let step = trace("Counter.step", 2)
    static var names: [String] = []
    static func bump() -> Int {
        let s = step
        count += s
        return count
    }
}

enum Level {
    case low, high
    static let all: [Level] = [.low, .high]
    static var greeting = "hi " + "there"
}

final class Registry {
    var items: [String] = []
    static let shared = Registry()
    func add(_ s: String) { items.append(s) }
}

print("start")
print(Counter.bump())
print(Counter.bump())
Counter.count = 0
print(Counter.count, Counter.step)
Counter.names.append("a")
Counter.names.append("b")
print(Counter.names)
print(Level.all.count, Level.all)
Level.greeting += "!"
print(Level.greeting)
Registry.shared.add("x")
Registry.shared.add("y")
print(Registry.shared.items)
print(Registry.shared === Registry.shared)
