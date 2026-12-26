let depth = 5

public protocol Node {
    func render() -> String
}

public struct Value: Node {
    public var tag: String
    public init(tag: String) {
        self.tag = tag
    }
    public func render() -> String {
        return helper(tag)
    }
}

public class Reader {
    public init() {}
}

func helper(_ s: String) -> String {
    return "<\(s)/>"
}

public func parse(_ s: String) -> Value {
    return Value(tag: s)
}

public func maxDepth() -> Int {
    return depth
}

public func describe(_ v: Value) -> String {
    return "xml " + v.render()
}

@_extern(c, "sqrt") func sqrt(_ x: Double) -> Double

public func xmlRoot() -> Double {
    return sqrt(4)
}

// The library's, not Json's.
public func pause() -> String {
    let d: Duration = .seconds(2)
    return "\(d)"
}

public typealias Id = String

public func generic<T>(_ x: T, times: Int) -> String {
    return "xml generic \(x) \(times)"
}
