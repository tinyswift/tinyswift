// Types of the standard library for programs that name one (`MORE` in
// more.rs, `moreNames` in the port), or print to a stream.
protocol TextOutputStream {
    mutating func write(_ string: String)
}
extension String: TextOutputStream {
    mutating func write(_ other: String) {
        self += other
    }
}
// `print(a, b, to: &stream)`, with the texts of what it prints.
func __tsPrintTo<S: TextOutputStream>(
    _ stream: inout S, _ items: [String], separator: String = " ", terminator: String = "\n"
) {
    var before = ""
    for item in items {
        stream.write(before)
        stream.write(item)
        before = separator
    }
    stream.write(terminator)
}
// The number in an `AnyHashable`: the same for one in any number type.
struct __AnyNumber: Hashable {
    var whole = 0
    var large: UInt64 = 0
    var part = 0.0
    init(_ x: Int) {
        whole = x
    }
    init(_ x: UInt64) {
        if x > UInt64(Int.max) {
            large = x
        } else {
            whole = Int(x)
        }
    }
    init(_ x: Double) {
        if let n = Int(exactly: x) {
            whole = n
        } else if let n = UInt64(exactly: x) {
            large = n
        } else {
            part = x
        }
    }
}
func __AnyHashable_number(_ x: Any) -> __AnyNumber? {
    switch x {
    case let n as Int: return __AnyNumber(n)
    case let n as Double: return __AnyNumber(n)
    case let n as UInt: return __AnyNumber(UInt64(n))
    case let n as Int8: return __AnyNumber(Int(n))
    case let n as Int16: return __AnyNumber(Int(n))
    case let n as Int32: return __AnyNumber(Int(n))
    case let n as Int64: return __AnyNumber(Int(n))
    case let n as UInt8: return __AnyNumber(Int(n))
    case let n as UInt16: return __AnyNumber(Int(n))
    case let n as UInt32: return __AnyNumber(Int(n))
    case let n as UInt64: return __AnyNumber(n)
    case let n as Float: return __AnyNumber(Double(n))
    default: return nil
    }
}
// A value of any type that can be hashed. (`x` becomes `AnyHashable(x)` where
// one is expected.)
struct AnyHashable: Hashable, CustomStringConvertible, CustomDebugStringConvertible {
    let base: Any
    let __number: __AnyNumber?
    let __hash: (inout Hasher) -> Void
    let __equals: (Any) -> Bool
    init<H: Hashable>(_ base: H) {
        self.base = base
        __number = __AnyHashable_number(base)
        __hash = { hasher in hasher.combine(base) }
        __equals = { other in
            if let x = other as? H {
                return x == base
            }
            return false
        }
    }
    static func == (a: AnyHashable, b: AnyHashable) -> Bool {
        if let x = a.__number, let y = b.__number {
            return x == y
        }
        return a.__equals(b.base)
    }
    func hash(into hasher: inout Hasher) {
        if let x = __number {
            hasher.combine(x)
        } else {
            __hash(&hasher)
        }
    }
    var description: String { "\(base)" }
    var debugDescription: String { "AnyHashable(\(String(reflecting: base)))" }
}
// How Swift lays out a `T` in memory.
struct MemoryLayout<T> {
    static var size: Int { __tsLayoutSize() }
    static var stride: Int { __tsLayoutStride() }
    static var alignment: Int { __tsLayoutAlignment() }
    static func size(ofValue value: T) -> Int { __tsLayoutSize() }
    static func stride(ofValue value: T) -> Int { __tsLayoutStride() }
    static func alignment(ofValue value: T) -> Int { __tsLayoutAlignment() }
}
// The numbers for the `T` where they are called (`memory_layout.rs`).
func __tsLayoutSize() -> Int { 0 }
func __tsLayoutStride() -> Int { 1 }
func __tsLayoutAlignment() -> Int { 1 }
