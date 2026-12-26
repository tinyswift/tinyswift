let depth = 3
var count = 0

public protocol Node {
    func render() -> String
}

public enum Value: Node {
    case number(Int)
    case text(String)

    public struct Path {
        public var parts: [String]
        public init(parts: [String]) {
            self.parts = parts
        }
        public func joined() -> String {
            return helper(parts.joined(separator: "."))
        }
    }

    public func render() -> String {
        switch self {
        case .number(let n):
            return "\(n)"
        case .text(let s):
            return helper(s)
        }
    }
}

public class Reader {
    let depth: Int
    public init() {
        depth = 7
    }
    public func level() -> Int {
        return depth
    }
}

public struct Stack<Element> {
    var items: [Element] = []
    public init() {}
    public mutating func push(_ x: Element) {
        items.append(x)
        count += 1
    }
    public var size: Int {
        return items.count
    }
}

func helper(_ s: String) -> String {
    return "\"\(s)\""
}

public func parse(_ s: String) -> Value {
    if let n = Int(s) {
        return .number(n)
    }
    return Value.text(s)
}

public func maxDepth() -> Int {
    return depth
}

public func describe(_ v: Value) -> String {
    return "json " + v.render()
}

public func total() -> Int {
    return count
}

public func wrap<T>(_ x: T) -> [T] {
    return [x]
}

@_extern(c, "sqrt") func sqrt(_ x: Double) -> Double

public func jsonRoot() -> Double {
    return sqrt(9)
}

// The library has a type of this name.
public struct Duration {
    public var ticks: Int
    public init(ticks: Int) {
        self.ticks = ticks
    }
}

public typealias Id = Int

public func generic<T>(_ x: T) -> String {
    return "json generic \(x)"
}

public func same(_ x: Int) -> String {
    return "json same"
}
