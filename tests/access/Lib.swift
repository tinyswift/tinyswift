// A library for tests/access: what other modules may use of it is checked
// by tests/access/main.swift and uses.swift (see `member_access` in
// tests/compile.rs, and scripts/swift-access.sh for Swift's own verdicts).

public protocol Named {
    var name: String { get }
    func greet(_ who: String) -> String
}

extension Named {
    public func hello() -> String {
        return greet("world")
    }
    func secret() -> String {
        return "secret " + name
    }
}

public struct Counter {
    public private(set) var count = 0
    public internal(set) var steps: [Int] = []
    public var label: String
    var hidden = 7
    public static let zero = Counter(label: "zero")
    static let internalZero = Counter(label: "internal")
    public static private(set) var made = 0

    public init(label: String) {
        self.label = label
        Counter.made += 1
    }
    init(count: Int) {
        self.count = count
        label = "counted"
    }
    init(quiet: Bool) {
        label = "quiet"
    }
    public init(quiet: Bool, volume: Int = 3) {
        label = "volume \(volume) \(quiet)"
    }

    public mutating func add(_ n: Int = 1) {
        count += n
        steps.append(n)
    }
    mutating func reset() {
        count = 0
    }
    public mutating func clear() -> Int {
        reset()
        self.reset()
        return half
    }
    public func describe(_ x: Int) -> String {
        return "Int \(x)"
    }
    func describe(_ x: Double) -> String {
        return "Double \(x)"
    }
    public subscript(i: Int) -> Int {
        return steps[i]
    }
    public internal(set) var double: Int {
        get { return count * 2 }
        set { count = newValue / 2 }
    }
    var half: Int {
        return count / 2
    }
    public enum Mode {
        case up
        case down
    }
    enum Trick {
        case jump
    }
    public struct Empty {
        public let size = 0
    }
}

extension Counter {
    public var isEmpty: Bool {
        return count == 0
    }
    var isFull: Bool {
        return !isEmpty
    }
}

public extension Counter {
    func fromPublicExtension() -> Int {
        return count + 100
    }
    internal func notFromIt() -> Int {
        return count
    }
}

public struct Row {
    let cells = [1, 2]
    public static let first = Row()
    subscript(i: Int) -> Int {
        return cells[i]
    }
}

public struct Point {
    public var x: Int
    public var y: Int
}

public func origin() -> Point {
    return Point(x: 0, y: 0)
}

public struct Pair<T> {
    public let first: T
    let second: T
    public init(_ a: T, _ b: T) {
        first = a
        second = b
    }
    public func swapped() -> Pair<T> {
        return Pair(second, first)
    }
    func inner() -> T {
        return second
    }
}

struct Hidden: Named {
    let name: String
    func greet(_ who: String) -> String {
        return name + " greets " + who
    }
}

public func someone() -> some Named {
    return Hidden(name: "someone")
}

public func anyone() -> any Named {
    return Hidden(name: "anyone")
}

public func introduce<T: Named>(_ x: T) -> String {
    return x.name + ": " + x.greet("you") + ", " + x.secret()
}

open class Shape {
    public let sides: Int
    var area = 1
    public init(sides: Int) {
        self.sides = sides
    }
    init(area: Int) {
        sides = 0
        self.area = area
    }
    open func draw() -> String {
        return "\(sides) sides"
    }
    public func fixed() -> String {
        return "fixed"
    }
    func internalOnly() -> String {
        return "internal"
    }
    public func both() -> String {
        return internalOnly() + " \(area)"
    }
}

public class Closed {
    public init() {}
}

open class Sealed {
    init() {}
    public static func make() -> Sealed {
        return Sealed()
    }
}

public class Plain {
    public let n = 5
}

public func makePlain() -> Plain {
    return Plain()
}

public private(set) var total = 0

public func addToTotal(_ n: Int) {
    total += n
}

public struct Money: Equatable, CustomStringConvertible {
    let cents: Int
    public init(cents: Int) {
        self.cents = cents
    }
    public var description: String {
        return "\(cents) cents"
    }
}
