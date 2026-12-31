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
// Which object a reference is to.
struct ObjectIdentifier: Hashable, Comparable, CustomDebugStringConvertible {
    let __bits: Int
    init<T: AnyObject>(_ x: T) {
        __bits = __tsObjectBits(x)
    }
    init(_ x: Any.Type) {
        __bits = x.__id
    }
    static func < (a: ObjectIdentifier, b: ObjectIdentifier) -> Bool { a.__bits < b.__bits }
    var debugDescription: String { "ObjectIdentifier(0x\(String(__bits, radix: 16)))" }
}
// What has an identity of its own: an object, if it does not say another.
protocol Identifiable<ID> {
    associatedtype ID: Hashable
    var id: ID { get }
}
extension Identifiable where Self: AnyObject {
    var id: ObjectIdentifier { ObjectIdentifier(self) }
}
// An iterator, or a sequence, of any type.
struct AnyIterator<Element>: IteratorProtocol, Sequence {
    let __next: () -> Element?
    init(_ body: @escaping () -> Element?) {
        __next = body
    }
    init<I: IteratorProtocol>(_ base: I) where I.Element == Element {
        var base = base
        __next = { base.next() }
    }
    func next() -> Element? { __next() }
    func makeIterator() -> AnyIterator<Element> { self }
}
struct AnySequence<Element>: Sequence {
    let __make: () -> AnyIterator<Element>
    init<S: Sequence>(_ base: S) where S.Element == Element {
        __make = { AnyIterator(base.makeIterator()) }
    }
    init<I: IteratorProtocol>(_ makeUnderlyingIterator: @escaping () -> I) where I.Element == Element {
        __make = { AnyIterator(makeUnderlyingIterator()) }
    }
    func makeIterator() -> AnyIterator<Element> { __make() }
}
struct IteratorSequence<Base: IteratorProtocol>: IteratorProtocol, Sequence {
    typealias Element = Base.Element
    var __base: Base
    init(_ base: Base) {
        __base = base
    }
    mutating func next() -> Base.Element? { __base.next() }
    func makeIterator() -> IteratorSequence<Base> { self }
}
// `sequence(first: 1) { $0 * 2 }`
struct UnfoldSequence<Element, State>: Sequence, IteratorProtocol {
    var __state: State
    let __step: (inout State) -> Element?
    var __done = false
    init(__state: State, __step: @escaping (inout State) -> Element?) {
        self.__state = __state
        self.__step = __step
    }
    mutating func next() -> Element? {
        if __done {
            return nil
        }
        if let x = __step(&__state) {
            return x
        }
        __done = true
        return nil
    }
    func makeIterator() -> UnfoldSequence<Element, State> { self }
}
typealias UnfoldFirstSequence<T> = UnfoldSequence<T, (T?, Bool)>
func sequence<T>(first: T, next: @escaping (T) -> T?) -> UnfoldSequence<T, (T?, Bool)> {
    let step: (inout (T?, Bool)) -> T? = { state in
        if state.1 {
            state.1 = false
            return state.0
        }
        guard let last = state.0 else {
            return nil
        }
        state.0 = next(last)
        return state.0
    }
    let start: (T?, Bool) = (first, true)
    return UnfoldSequence(__state: start, __step: step)
}
func sequence<T, State>(state: State, next: @escaping (inout State) -> T?) -> UnfoldSequence<T, State> {
    return UnfoldSequence(__state: state, __step: next)
}
func numericCast<T: BinaryInteger, U: BinaryInteger>(_ x: T) -> U {
    return U(x)
}
func withExtendedLifetime<T, R>(_ x: T, _ body: () throws -> R) rethrows -> R {
    return try body()
}
func withExtendedLifetime<T, R>(_ x: T, _ body: (T) throws -> R) rethrows -> R {
    return try body(x)
}
