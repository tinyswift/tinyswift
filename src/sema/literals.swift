// Protocols of the standard library written in Swift, for both compilers:
// raw values, literals and option sets. The checkers turn a literal where
// such a type is expected into a call of its initializer (literals.rs,
// selfhost/literals.swift).
protocol RawRepresentable {
    associatedtype RawValue
    init?(rawValue: RawValue)
    var rawValue: RawValue { get }
}
// What a type with a raw value and more gets in place of the synthesized `==`
// and `hash(into:)` (`compares_raw` in literals.rs).
protocol __RawEquatable: RawRepresentable {}
extension __RawEquatable {
    static func == (a: Self, b: Self) -> Bool {
        return a.rawValue == b.rawValue
    }
}
protocol __RawHashable: RawRepresentable {}
extension __RawHashable {
    func hash(into hasher: inout Hasher) {
        hasher.combine(rawValue)
    }
}
// What the compiler makes from a literal: only built-in types.
protocol _ExpressibleByBuiltinLiteral {}
protocol ExpressibleByNilLiteral {
    init(nilLiteral: ())
}
protocol ExpressibleByBooleanLiteral {
    associatedtype BooleanLiteralType: _ExpressibleByBuiltinLiteral
    init(booleanLiteral value: BooleanLiteralType)
}
protocol ExpressibleByIntegerLiteral {
    associatedtype IntegerLiteralType: _ExpressibleByBuiltinLiteral
    init(integerLiteral value: IntegerLiteralType)
}
protocol ExpressibleByFloatLiteral {
    associatedtype FloatLiteralType: _ExpressibleByBuiltinLiteral
    init(floatLiteral value: FloatLiteralType)
}
protocol ExpressibleByUnicodeScalarLiteral {
    associatedtype UnicodeScalarLiteralType: _ExpressibleByBuiltinLiteral
    init(unicodeScalarLiteral value: UnicodeScalarLiteralType)
}
protocol ExpressibleByExtendedGraphemeClusterLiteral: ExpressibleByUnicodeScalarLiteral {
    associatedtype ExtendedGraphemeClusterLiteralType: _ExpressibleByBuiltinLiteral
    init(extendedGraphemeClusterLiteral value: ExtendedGraphemeClusterLiteralType)
}
extension ExpressibleByExtendedGraphemeClusterLiteral
where ExtendedGraphemeClusterLiteralType == UnicodeScalarLiteralType {
    init(unicodeScalarLiteral value: ExtendedGraphemeClusterLiteralType) {
        self.init(extendedGraphemeClusterLiteral: value)
    }
}
protocol ExpressibleByStringLiteral: ExpressibleByExtendedGraphemeClusterLiteral {
    associatedtype StringLiteralType: _ExpressibleByBuiltinLiteral
    init(stringLiteral value: StringLiteralType)
}
extension ExpressibleByStringLiteral where StringLiteralType == ExtendedGraphemeClusterLiteralType {
    init(extendedGraphemeClusterLiteral value: StringLiteralType) {
        self.init(stringLiteral: value)
    }
}
protocol ExpressibleByStringInterpolation: ExpressibleByStringLiteral {
}
protocol ExpressibleByArrayLiteral {
    associatedtype ArrayLiteralElement
    init(arrayLiteral elements: ArrayLiteralElement...)
}
protocol ExpressibleByDictionaryLiteral {
    associatedtype Key
    associatedtype Value
    init(dictionaryLiteral elements: (Key, Value)...)
}
protocol SetAlgebra: Equatable, ExpressibleByArrayLiteral {
    associatedtype Element
    init()
    func contains(_ member: Element) -> Bool
    func union(_ other: Self) -> Self
    func intersection(_ other: Self) -> Self
    func symmetricDifference(_ other: Self) -> Self
    mutating func insert(_ newMember: Element) -> (inserted: Bool, memberAfterInsert: Element)
    mutating func remove(_ member: Element) -> Element?
    mutating func update(with newMember: Element) -> Element?
    mutating func formUnion(_ other: Self)
    mutating func formIntersection(_ other: Self)
    mutating func formSymmetricDifference(_ other: Self)
    func subtracting(_ other: Self) -> Self
    func isSubset(of other: Self) -> Bool
    func isDisjoint(with other: Self) -> Bool
    func isSuperset(of other: Self) -> Bool
    var isEmpty: Bool { get }
    mutating func subtract(_ other: Self)
}
extension SetAlgebra {
    init(arrayLiteral elements: Element...) {
        self.init()
        for e in elements {
            insert(e)
        }
    }
    init(_ elements: [Element]) {
        self.init()
        for e in elements {
            insert(e)
        }
    }
    mutating func subtract(_ other: Self) {
        formIntersection(symmetricDifference(other))
    }
    func isSubset(of other: Self) -> Bool {
        return intersection(other) == self
    }
    func isSuperset(of other: Self) -> Bool {
        return other.isSubset(of: self)
    }
    func isDisjoint(with other: Self) -> Bool {
        return intersection(other).isEmpty
    }
    func subtracting(_ other: Self) -> Self {
        return intersection(symmetricDifference(other))
    }
    var isEmpty: Bool {
        return self == Self()
    }
    func isStrictSuperset(of other: Self) -> Bool {
        return isSuperset(of: other) && self != other
    }
    func isStrictSubset(of other: Self) -> Bool {
        return other.isStrictSuperset(of: self)
    }
}
protocol OptionSet: SetAlgebra, RawRepresentable {
    associatedtype Element = Self
    init(rawValue: RawValue)
}
extension OptionSet {
    func union(_ other: Self) -> Self {
        var r = self
        r.formUnion(other)
        return r
    }
    func intersection(_ other: Self) -> Self {
        var r = self
        r.formIntersection(other)
        return r
    }
    func symmetricDifference(_ other: Self) -> Self {
        var r = self
        r.formSymmetricDifference(other)
        return r
    }
}
extension OptionSet where Element == Self {
    func contains(_ member: Self) -> Bool {
        return isSuperset(of: member)
    }
    @discardableResult
    mutating func insert(_ newMember: Element) -> (inserted: Bool, memberAfterInsert: Element) {
        let old = intersection(newMember)
        let isNew = old != newMember
        if isNew {
            formUnion(newMember)
        }
        return (isNew, isNew ? newMember : old)
    }
    @discardableResult
    mutating func remove(_ member: Element) -> Element? {
        let common = intersection(member)
        if common.isEmpty {
            return nil
        }
        subtract(member)
        return common
    }
    @discardableResult
    mutating func update(with newMember: Element) -> Element? {
        let r = intersection(newMember)
        formUnion(newMember)
        return r.isEmpty ? nil : r
    }
}
extension OptionSet where RawValue: FixedWidthInteger {
    init() {
        self.init(rawValue: 0)
    }
    mutating func formUnion(_ other: Self) {
        self = Self(rawValue: rawValue | other.rawValue)
    }
    mutating func formIntersection(_ other: Self) {
        self = Self(rawValue: rawValue & other.rawValue)
    }
    mutating func formSymmetricDifference(_ other: Self) {
        self = Self(rawValue: rawValue ^ other.rawValue)
    }
}
// What `hash(into:)` feeds. A dictionary finds its keys by `__tsHash(key)`,
// which every backend makes for the built-in types and for structs without a
// `hash(into:)` of their own; for other types it calls one of the functions
// `__tsHashed...` (hashing.rs, selfhost/hashing.swift).
struct Hasher {
    var __state = 0
    init() {}
    mutating func combine<H: Hashable>(_ value: H) {
        value.hash(into: &self)
    }
    mutating func __combine<H: Hashable>(_ value: H) {
        __state = (__state ^ __tsHash(value)) &* 1099511628211 &+ 40503
    }
    func finalize() -> Int {
        return __state
    }
}
func __tsHashValue<T: Hashable>(_ value: T) -> Int {
    var hasher = Hasher()
    hasher.combine(value)
    return hasher.finalize()
}
func __tsHashed<T: Hashable>(_ value: T) -> Int {
    var hasher = Hasher()
    value.hash(into: &hasher)
    return hasher.finalize()
}
func __tsHashedOptional<T: Hashable>(_ value: T?) -> Int {
    guard let v = value else {
        return 0
    }
    return __tsHash(v) &+ 1
}
func __tsHashedArray<T: Hashable>(_ values: [T]) -> Int {
    var hasher = Hasher()
    hasher.combine(values.count)
    for v in values {
        hasher.combine(v)
    }
    return hasher.finalize()
}
func __tsHashedDictionary<K: Hashable, V: Hashable>(_ values: [K: V]) -> Int {
    // The same in any order.
    var sum = values.count
    for (k, v) in values {
        var hasher = Hasher()
        hasher.combine(k)
        hasher.combine(v)
        sum = sum &+ hasher.finalize()
    }
    return sum
}
protocol CustomDebugStringConvertible {
    var debugDescription: String { get }
}
// `String(reflecting:)`, `debugPrint` and `debugDescription` of built-in
// types call this (debugging.rs, selfhost/debugging.swift): an array shows
// its elements that way.
func __tsReflect<T>(_ value: T) -> String {
    let s = "\([value])"
    return _tsSubstring(s, 1, _tsStrCount(s) - 1)
}
// `Optional(x)`.
func __tsOptional<T: ~Copyable>(_ value: consuming T) -> T? {
    return value
}
struct StaticString: _ExpressibleByBuiltinLiteral, ExpressibleByStringLiteral, CustomStringConvertible, CustomDebugStringConvertible {
    let __text: String
    init(stringLiteral value: String) {
        __text = value
    }
    var description: String {
        return __text
    }
    var debugDescription: String {
        return __tsReflect(__text)
    }
    var utf8CodeUnitCount: Int {
        return __text.utf8.count
    }
    var isASCII: Bool {
        return __text.utf8.allSatisfy { $0 < 128 }
    }
    var hasPointerRepresentation: Bool {
        return true
    }
}
// What iterates over itself.
protocol __OwnIterator {}
extension __OwnIterator {
    func makeIterator() -> Self {
        return self
    }
}
