// Access control modifiers are accepted; in one module they change nothing.
public struct Counter {
    public private(set) var count = 0
    public init() {}
    public mutating func bump() {
        count += Counter.step
    }
    fileprivate static let step = 2
}

private func helper() -> Int {
    return 40
}

internal final class Box {
    public var value = 1
    init() {}
}

open class Base {
    open func name() -> String {
        return "base"
    }
    public init() {}
}

let open = 5
var c = Counter()
c.bump()
print(c.count + helper(), Box().value, open, Base().name())
