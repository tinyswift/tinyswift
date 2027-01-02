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
func __String_write<S: TextOutputStream>(_ s: String, to stream: inout S) {
    stream.write(s)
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
    init(_ x: AnyObject) {
        __bits = __heldObjectBits(x)
    }
    init(_ x: Any.Type) {
        __bits = x.__id
    }
    static func < (a: ObjectIdentifier, b: ObjectIdentifier) -> Bool { a.__bits < b.__bits }
    var debugDescription: String { "ObjectIdentifier(0x\(String(__bits, radix: 16)))" }
}
func __heldObjectBits<T: AnyObject>(_ x: T) -> Int { __tsObjectBits(x) }
// Whether only `object` refers to its object. Every object starts with the
// number of references to it.
func isKnownUniquelyReferenced<T: AnyObject>(_ object: inout T) -> Bool {
    let bits = __tsObjectBits(object)
    return __tsReferences(bits) == 1
}
func isKnownUniquelyReferenced<T: AnyObject>(_ object: inout T?) -> Bool {
    if object == nil {
        return false
    }
    let bits = __tsObjectBits(object!)
    return __tsReferences(bits) == 1
}
// What has an identity of its own: an object, if it does not say another.
protocol LosslessStringConvertible: CustomStringConvertible {
    init?(_ description: String)
}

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
struct Unmanaged<Instance: AnyObject> {
    let __bits: Int
    static func passRetained(_ value: Instance) -> Unmanaged<Instance> {
        return Unmanaged(__bits: __tsKept(value))
    }
    static func passUnretained(_ value: Instance) -> Unmanaged<Instance> {
        return Unmanaged(__bits: __tsObjectBits(value))
    }
    static func fromOpaque(_ value: UnsafeRawPointer) -> Unmanaged<Instance> {
        return Unmanaged(__bits: Int(bitPattern: value))
    }
    func toOpaque() -> UnsafeMutableRawPointer {
        return UnsafeMutableRawPointer(bitPattern: __bits)!
    }
    func takeRetainedValue() -> Instance {
        let value: Instance = __tsTaken(__bits)
        return value
    }
    func takeUnretainedValue() -> Instance {
        let value: Instance = __tsTaken(__bits)
        _ = __tsKept(value)
        return value
    }
    func _withUnsafeGuaranteedRef<R>(_ body: (Instance) throws -> R) rethrows -> R {
        return try body(takeUnretainedValue())
    }
    func retain() -> Unmanaged<Instance> {
        _ = __tsKept(takeUnretainedValue())
        return self
    }
    func release() {
        _ = takeRetainedValue()
    }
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
func unsafeBitCast<T, U>(_ x: T, to type: U.Type) -> U {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    defer { p.deallocate() }
    p[0] = x
    return UnsafeRawPointer(p).load(as: U.self)
}
func withoutActuallyEscaping<C, R>(_ closure: C, do body: (C) throws -> R) rethrows -> R {
    return try body(closure)
}
func _isDebugAssertConfiguration() -> Bool {
    var checked = false
    assert(
        {
            checked = true
            return true
        }())
    return checked
}
func __String_withCString<R>(_ s: String, _ body: (UnsafePointer<Int8>) throws -> R) rethrows -> R {
    let bytes = Array(s.utf8)
    let p = UnsafeMutablePointer<Int8>.allocate(capacity: bytes.count + 1)
    defer { p.deallocate() }
    for i in 0..<bytes.count {
        p[i] = Int8(bitPattern: bytes[i])
    }
    p[bytes.count] = 0
    return try body(UnsafePointer(p))
}
extension __StringIndex {
    init(utf16Offset offset: Int, in s: String) {
        var at = 0
        var units = 0
        for scalar in s.unicodeScalars {
            if units >= offset {
                break
            }
            units += scalar.value > 0xffff ? 2 : 1
            at += scalar.value < 0x80 ? 1 : scalar.value < 0x800 ? 2 : scalar.value < 0x10000 ? 3 : 4
        }
        self.init(_offset: at)
    }
    func utf16Offset(in s: String) -> Int {
        return String(s[..<self]).utf16.count
    }
}
// What takes the parts of a literal with `\(...)`.
protocol StringInterpolationProtocol {
    init(literalCapacity: Int, interpolationCount: Int)
    mutating func appendLiteral(_ literal: String)
}
struct DefaultStringInterpolation: StringInterpolationProtocol, CustomStringConvertible {
    var description = ""
    init(literalCapacity: Int, interpolationCount: Int) {
    }
    mutating func appendLiteral(_ literal: String) {
        description += literal
    }
    mutating func write(_ string: String) {
        description += string
    }
    mutating func appendInterpolation<T>(_ value: T) {
        description += "\(value)"
    }
    mutating func appendInterpolation<T>(_ value: T?, default other: @autoclosure () -> String) {
        if let value {
            description += "\(value)"
        } else {
            description += other()
        }
    }
}
extension String {
    init(stringInterpolation: DefaultStringInterpolation) {
        self = stringInterpolation.description
    }
}
// `xs.lazy`: what `map` and `filter` give is made when it is asked for.
struct LazySequence<Base: Sequence>: Sequence {
    typealias Element = Base.Element
    let __base: Base
    init(_ base: Base) {
        __base = base
    }
    func makeIterator() -> Base.Iterator { __base.makeIterator() }
    var lazy: LazySequence<Base> { self }
    var elements: LazySequence<Base> { self }
    // A sequence whose iterators `make` gives.
    func __made<U>(_ make: @escaping (Base.Iterator) -> AnyIterator<U>) -> LazySequence<AnySequence<U>> {
        let base = __base
        let all: () -> AnyIterator<U> = { make(base.makeIterator()) }
        return LazySequence<AnySequence<U>>(AnySequence<U>(all))
    }
    func map<U>(_ transform: @escaping (Base.Element) -> U) -> LazySequence<AnySequence<U>> {
        return __made { (i: Base.Iterator) -> AnyIterator<U> in
            var i = i
            return AnyIterator<U> { () -> U? in
                guard let x = i.next() else {
                    return nil
                }
                return transform(x)
            }
        }
    }
    func compactMap<U>(_ transform: @escaping (Base.Element) -> U?) -> LazySequence<AnySequence<U>> {
        return __made { (i: Base.Iterator) -> AnyIterator<U> in
            var i = i
            return AnyIterator<U> { () -> U? in
                while let x = i.next() {
                    if let y = transform(x) {
                        return y
                    }
                }
                return nil
            }
        }
    }
    func flatMap<S: Sequence>(_ transform: @escaping (Base.Element) -> S) -> LazySequence<AnySequence<S.Element>> {
        return __made { (i: Base.Iterator) -> AnyIterator<S.Element> in
            var i = i
            var inner: S.Iterator? = nil
            return AnyIterator<S.Element> { () -> S.Element? in
                while true {
                    if let y = inner?.next() {
                        return y
                    }
                    guard let x = i.next() else {
                        return nil
                    }
                    inner = transform(x).makeIterator()
                }
            }
        }
    }
    func filter(_ isIncluded: @escaping (Base.Element) -> Bool) -> LazySequence<AnySequence<Base.Element>> {
        return __made { (i: Base.Iterator) -> AnyIterator<Base.Element> in
            var i = i
            return AnyIterator<Base.Element> { () -> Base.Element? in
                while let x = i.next() {
                    if isIncluded(x) {
                        return x
                    }
                }
                return nil
            }
        }
    }
    func prefix(_ maxLength: Int) -> LazySequence<AnySequence<Base.Element>> {
        precondition(maxLength >= 0, "Can't take a prefix of negative length from a sequence")
        return __made { (i: Base.Iterator) -> AnyIterator<Base.Element> in
            var i = i
            var left = maxLength
            return AnyIterator<Base.Element> { () -> Base.Element? in
                if left == 0 {
                    return nil
                }
                left -= 1
                return i.next()
            }
        }
    }
    func prefix(while predicate: @escaping (Base.Element) -> Bool) -> LazySequence<AnySequence<Base.Element>> {
        return __made { (i: Base.Iterator) -> AnyIterator<Base.Element> in
            var i = i
            var done = false
            return AnyIterator<Base.Element> { () -> Base.Element? in
                if !done, let x = i.next(), predicate(x) {
                    return x
                }
                done = true
                return nil
            }
        }
    }
    func dropFirst(_ k: Int = 1) -> LazySequence<AnySequence<Base.Element>> {
        precondition(k >= 0, "Can't drop a negative number of elements from a sequence")
        return __made { (i: Base.Iterator) -> AnyIterator<Base.Element> in
            var i = i
            var left = k
            return AnyIterator<Base.Element> { () -> Base.Element? in
                while left > 0 {
                    left -= 1
                    if i.next() == nil {
                        left = 0
                        return nil
                    }
                }
                return i.next()
            }
        }
    }
    func drop(while predicate: @escaping (Base.Element) -> Bool) -> LazySequence<AnySequence<Base.Element>> {
        return __made { (i: Base.Iterator) -> AnyIterator<Base.Element> in
            var i = i
            var dropped = false
            return AnyIterator<Base.Element> { () -> Base.Element? in
                while let x = i.next() {
                    if dropped || !predicate(x) {
                        dropped = true
                        return x
                    }
                }
                return nil
            }
        }
    }
    var first: Base.Element? {
        var i = __base.makeIterator()
        return i.next()
    }
    var isEmpty: Bool { first == nil }
    var last: Base.Element? {
        var x: Base.Element? = nil
        for y in __base {
            x = y
        }
        return x
    }
    var count: Int {
        var n = 0
        for _ in __base {
            n += 1
        }
        return n
    }
}
func __tsLazy<S: Sequence>(_ base: S) -> LazySequence<S> {
    return LazySequence<S>(base)
}
// Random numbers from a generator, the same ones as Swift makes from it.
protocol RandomNumberGenerator {
    mutating func next() -> UInt64
}
extension RandomNumberGenerator {
    mutating func next<T: FixedWidthInteger & UnsignedInteger>() -> T {
        let x: UInt64 = next()
        return T(truncatingIfNeeded: x)
    }
    mutating func next<T: FixedWidthInteger & UnsignedInteger>(upperBound: T) -> T {
        precondition(upperBound != 0, "upperBound cannot be zero.")
        let x: UInt64 = next()
        var m = T(truncatingIfNeeded: x).multipliedFullWidth(by: upperBound)
        if m.low < upperBound {
            let t = (0 &- upperBound) % upperBound
            while m.low < t {
                let again: UInt64 = next()
                m = T(truncatingIfNeeded: again).multipliedFullWidth(by: upperBound)
            }
        }
        return m.high
    }
}
struct SystemRandomNumberGenerator: RandomNumberGenerator {
    mutating func next() -> UInt64 {
        return __tsRandomNext()
    }
}
func __tsRandomIn<T: FixedWidthInteger, G: RandomNumberGenerator>(_ range: Range<T>, using g: inout G) -> T {
    precondition(range.lowerBound < range.upperBound, "Can't get random value with an empty range")
    let span = T.Magnitude(truncatingIfNeeded: range.upperBound &- range.lowerBound)
    return range.lowerBound &+ T(truncatingIfNeeded: g.next(upperBound: span))
}
func __tsRandomIn<T: FixedWidthInteger, G: RandomNumberGenerator>(_ range: ClosedRange<T>, using g: inout G) -> T {
    let low = range.lowerBound
    let span = T.Magnitude(truncatingIfNeeded: range.upperBound &- low)
    if span &+ 1 == 0 {
        let x: UInt64 = g.next()
        return T(truncatingIfNeeded: x)
    }
    return low &+ T(truncatingIfNeeded: g.next(upperBound: span + 1))
}
func __tsRandomDoubleIn<G: RandomNumberGenerator>(_ range: Range<Double>, using g: inout G) -> Double {
    let (low, high) = (range.lowerBound, range.upperBound)
    precondition(low < high, "Can't get random value with an empty range")
    precondition((high - low).isFinite, "There is no uniform distribution on an infinite range")
    while true {
        let x: UInt64 = g.next()
        let r = (high - low) * (Double(x & (1 << 53 - 1)) * (Double.ulpOfOne / 2)) + low
        if r != high {
            return r
        }
    }
}
func __tsRandomDoubleIn<G: RandomNumberGenerator>(_ range: ClosedRange<Double>, using g: inout G) -> Double {
    let (low, high) = (range.lowerBound, range.upperBound)
    precondition((high - low).isFinite, "There is no uniform distribution on an infinite range")
    let most: UInt64 = 1 << 53
    let x = g.next(upperBound: most + 1)
    return x == most ? high : (high - low) * (Double(x) * (Double.ulpOfOne / 2)) + low
}
func __tsRandomFloatIn<G: RandomNumberGenerator>(_ range: Range<Float>, using g: inout G) -> Float {
    let (low, high) = (range.lowerBound, range.upperBound)
    precondition(low < high, "Can't get random value with an empty range")
    precondition((high - low).isFinite, "There is no uniform distribution on an infinite range")
    while true {
        let x: UInt64 = g.next()
        let r = (high - low) * (Float(x & (1 << 24 - 1)) * (Float.ulpOfOne / 2)) + low
        if r != high {
            return r
        }
    }
}
func __tsRandomFloatIn<G: RandomNumberGenerator>(_ range: ClosedRange<Float>, using g: inout G) -> Float {
    let (low, high) = (range.lowerBound, range.upperBound)
    precondition((high - low).isFinite, "There is no uniform distribution on an infinite range")
    let most: UInt32 = 1 << 24
    let x = g.next(upperBound: most + 1)
    return x == most ? high : (high - low) * (Float(x) * (Float.ulpOfOne / 2)) + low
}
func __tsRandomBool<G: RandomNumberGenerator>(using g: inout G) -> Bool {
    let x: UInt64 = g.next()
    return (x >> 17) & 1 == 0
}
func __Array_shuffle<T, G: RandomNumberGenerator>(_ xs: inout [T], using g: inout G) {
    var left = xs.count
    var i = 0
    while left > 1 {
        xs.swapAt(i, i + __tsRandomIn(0..<left, using: &g))
        left -= 1
        i += 1
    }
}
func __Array_shuffled<T, G: RandomNumberGenerator>(_ xs: [T], using g: inout G) -> [T] {
    var all = xs
    __Array_shuffle(&all, using: &g)
    return all
}
func __Array_randomElement<T, G: RandomNumberGenerator>(_ xs: [T], using g: inout G) -> T? {
    return xs.isEmpty ? nil : xs[__tsRandomIn(0..<xs.count, using: &g)]
}
func __Dictionary_randomElement<K, V, G: RandomNumberGenerator>(
    _ d: [K: V], using g: inout G
) -> (key: K, value: V)? {
    return __Array_randomElement(Array(d), using: &g)
}
func __String_randomElement<G: RandomNumberGenerator>(_ s: String, using g: inout G) -> Character? {
    return __Array_randomElement(Array(s), using: &g)
}
extension Set {
    func randomElement<G: RandomNumberGenerator>(using g: inout G) -> Element? {
        return __Array_randomElement(Array(self), using: &g)
    }
}
extension Range where Bound == Int {
    func randomElement<G: RandomNumberGenerator>(using g: inout G) -> Int? {
        return isEmpty ? nil : __tsRandomIn(self, using: &g)
    }
    func shuffled() -> [Int] {
        return Array(self).shuffled()
    }
    func shuffled<G: RandomNumberGenerator>(using g: inout G) -> [Int] {
        return __Array_shuffled(Array(self), using: &g)
    }
}
extension ClosedRange where Bound == Int {
    func randomElement<G: RandomNumberGenerator>(using g: inout G) -> Int? {
        return __tsRandomIn(self, using: &g)
    }
    func shuffled() -> [Int] {
        return Array(self).shuffled()
    }
    func shuffled<G: RandomNumberGenerator>(using g: inout G) -> [Int] {
        return __Array_shuffled(Array(self), using: &g)
    }
}

// `weak var x: C?` in a struct is `@__Weakly var x: C? = nil` (see
// `weak_in_structs` in wrappers.rs, `weakInStructs` in the port). Copies share
// the box, which never changes.
final class __WeakHolder<T> {
    weak var value: T?
    init(_ value: T?) {
        self.value = value
    }
}
struct __Weakly<T> {
    var __box: __WeakHolder<T>
    init(wrappedValue: T?) {
        __box = __WeakHolder<T>(wrappedValue)
    }
    var wrappedValue: T? {
        get {
            return __box.value
        }
        set {
            __box = __WeakHolder<T>(newValue)
        }
    }
}
struct __Unownedly<T> {
    var __box: __WeakHolder<T>
    init(wrappedValue: T) {
        __box = __WeakHolder<T>(wrappedValue)
    }
    var wrappedValue: T {
        get {
            guard let value = __box.value else {
                fatalError("Attempted to read an unowned reference but the object was already deallocated")
            }
            return value
        }
        set {
            __box = __WeakHolder<T>(newValue)
        }
    }
}

// Text that ends with a 0, as C has it.
func __tsCBytes(_ p: UnsafePointer<Int8>) -> [UInt8] {
    var bytes: [UInt8] = []
    var i = 0
    while p[i] != 0 {
        bytes.append(UInt8(bitPattern: p[i]))
        i += 1
    }
    return bytes
}
func __String_init(cString xs: [UInt8]) -> String {
    guard let end = xs.firstIndex(of: 0) else {
        fatalError("input of String.init(cString:) must be null-terminated")
    }
    return String(decoding: xs[..<end], as: UTF8.self)
}
func __String_init(cString xs: [Int8]) -> String {
    return __String_init(cString: xs.map { UInt8(bitPattern: $0) })
}
func __String_init(cString p: UnsafePointer<Int8>) -> String {
    return String(decoding: __tsCBytes(p), as: UTF8.self)
}
func __String_init(cString p: UnsafePointer<UInt8>) -> String {
    var bytes: [UInt8] = []
    var i = 0
    while p[i] != 0 {
        bytes.append(p[i])
        i += 1
    }
    return String(decoding: bytes, as: UTF8.self)
}
func __String_init(validatingCString xs: [Int8]) -> String? {
    guard let end = xs.firstIndex(of: 0) else {
        fatalError("input of String.init(validatingCString:) must be null-terminated")
    }
    return __tsValidUTF8(xs[..<end])
}
func __String_init(validatingUTF8 xs: [Int8]) -> String? {
    return __String_init(validatingCString: xs)
}
func __String_init(validatingUTF8 p: UnsafePointer<Int8>) -> String? {
    return __String_init(validatingCString: p)
}
func __String_init(validatingCString p: UnsafePointer<Int8>) -> String? {
    let bytes = __tsCBytes(p)
    let text = String(decoding: bytes, as: UTF8.self)
    return Array(text.utf8) == bytes ? text : nil
}
