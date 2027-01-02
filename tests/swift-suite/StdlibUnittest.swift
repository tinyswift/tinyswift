// A small replacement for the StdlibUnittest module of the Swift project,
// for running that project's tests with tinyswift. scripts/swift-suite.py
// adds the declarations a test uses to the test. A failed expectation prints
// a line that starts with "@@FAIL".

func expectFailed(_ what: String) {
    print("@@FAIL \(what)")
}

func expectEqual<T: Equatable>(_ expected: T, _ actual: T, _ message: String = "") {
    if expected != actual { expectFailed("expectEqual: \(expected) and \(actual) \(message)") }
}

func expectNotEqual<T: Equatable>(_ expected: T, _ actual: T, _ message: String = "") {
    if expected == actual { expectFailed("expectNotEqual: \(expected) \(message)") }
}

func expectLT<T: Comparable>(_ lhs: T, _ rhs: T, _ message: String = "") {
    if !(lhs < rhs) { expectFailed("expectLT: \(lhs) and \(rhs) \(message)") }
    if !(rhs > lhs) { expectFailed("expectLT flipped: \(lhs) and \(rhs) \(message)") }
}

func expectLE<T: Comparable>(_ lhs: T, _ rhs: T, _ message: String = "") {
    if !(lhs <= rhs) { expectFailed("expectLE: \(lhs) and \(rhs) \(message)") }
    if !(rhs >= lhs) { expectFailed("expectLE flipped: \(lhs) and \(rhs) \(message)") }
}

func expectGT<T: Comparable>(_ lhs: T, _ rhs: T, _ message: String = "") {
    if !(lhs > rhs) { expectFailed("expectGT: \(lhs) and \(rhs) \(message)") }
    if !(rhs < lhs) { expectFailed("expectGT flipped: \(lhs) and \(rhs) \(message)") }
}

func expectGE<T: Comparable>(_ lhs: T, _ rhs: T, _ message: String = "") {
    if !(lhs >= rhs) { expectFailed("expectGE: \(lhs) and \(rhs) \(message)") }
    if !(rhs <= lhs) { expectFailed("expectGE flipped: \(lhs) and \(rhs) \(message)") }
}

func expectTrue(_ actual: Bool, _ message: String = "") {
    if !actual { expectFailed("expectTrue \(message)") }
}

func expectFalse(_ actual: Bool, _ message: String = "") {
    if actual { expectFailed("expectFalse \(message)") }
}

func expectNil<T>(_ value: T?, _ message: String = "") {
    if value != nil { expectFailed("expectNil \(message)") }
}

@discardableResult
func expectNotNil<T>(_ value: T?, _ message: String = "") -> T? {
    if value == nil { expectFailed("expectNotNil \(message)") }
    return value
}

func expectUnreachable(_ message: String = "", file: String = "", line: UInt = 0) {
    expectFailed("expectUnreachable \(message)")
}

func expectUnreachableCatch(_ error: any Error, _ message: String = "") {
    expectFailed("error \(error) \(message)")
}

func expectDoesNotThrow(_ test: () throws -> Void, _ message: String = "") {
    do { try test() } catch { expectFailed("expectDoesNotThrow: \(error) \(message)") }
}

func expectCrashLater(withMessage message: String = "") {
    print("@@CRASH")
}

func expectPrinted<T>(_ expected: String, _ value: T, _ message: String = "") {
    if expected != "\(value)" { expectFailed("expectPrinted: \(expected) and \(value) \(message)") }
}

func expectEqualSequence<A: Sequence, B: Sequence>(_ expected: A, _ actual: B, _ message: String = "")
where A.Element == B.Element, A.Element: Equatable {
    if !expected.elementsEqual(actual) { expectFailed("expectEqualSequence: \(expected) and \(actual) \(message)") }
}

func expectEqualSequence<A: Sequence, B: Sequence>(
    _ expected: A, _ actual: B, _ message: String = "", sameValue: (A.Element, A.Element) -> Bool
) where A.Element == B.Element {
    if !expected.elementsEqual(actual, by: sameValue) {
        expectFailed("expectEqualSequence: \(expected) and \(actual) \(message)")
    }
}

func expectEqualsUnordered<T: Hashable>(_ expected: [T], _ actual: [T], _ message: String = "") {
    var counts: [T: Int] = [:]
    for x in expected { counts[x, default: 0] += 1 }
    for x in actual { counts[x, default: 0] -= 1 }
    if counts.values.contains(where: { $0 != 0 }) {
        expectFailed("expectEqualsUnordered: \(expected) and \(actual) \(message)")
    }
}

func expectType<T>(_: T.Type, _ x: inout T) {}
func expectEqualType<T>(_: T.Type, _: T.Type) {}
func expectSequenceType<X: Sequence>(_ x: X) -> X { return x }

func expectThrows<E: Error & Equatable>(_ expected: E? = nil, _ test: () throws -> Void, _ message: String = "") {
    do {
        try test()
        expectFailed("expectThrows: no error \(message)")
    } catch let error as E {
        if let expected, expected != error { expectFailed("expectThrows: \(expected) and \(error) \(message)") }
    } catch {
        expectFailed("expectThrows: unexpected \(error) \(message)")
    }
}

func expectOptionalEqual<T: Equatable>(_ expected: T, _ actual: T?, _ message: String = "") {
    if actual != expected { expectFailed("expectOptionalEqual: \(expected) and \(String(describing: actual)) \(message)") }
}

func checkEquatable<C: Collection>(
    _ instances: C, oracle: (C.Index, C.Index) -> Bool, allowBrokenTransitivity: Bool = false, _ message: String = ""
) where C.Element: Equatable {
    for i in instances.indices {
        let x = instances[i]
        if x != x { expectFailed("checkEquatable: \(x) differs from itself \(message)") }
        for j in instances.indices {
            let y = instances[j], expected = oracle(i, j)
            if (x == y) != expected || (x != y) == expected {
                expectFailed("checkEquatable: \(x) and \(y), expected \(expected) \(message)")
            }
        }
    }
}

func hashOf<T: Hashable>(_ x: T, seed: Int) -> Int {
    var hasher = Hasher()
    hasher.combine(seed)
    hasher.combine(x)
    return hasher.finalize()
}

func checkHashable<C: Collection>(
    _ instances: C, equalityOracle: (C.Index, C.Index) -> Bool, allowBrokenTransitivity: Bool = false,
    allowIncompleteHashing: Bool = false, _ message: String = ""
) where C.Element: Hashable {
    checkEquatable(instances, oracle: equalityOracle, allowBrokenTransitivity: allowBrokenTransitivity, message)
    for i in instances.indices {
        for j in instances.indices {
            let x = instances[i], y = instances[j]
            if x == y {
                if x.hashValue != y.hashValue { expectFailed("checkHashable: hash values of \(x) and \(y) \(message)") }
            } else if !allowIncompleteHashing && (0..<4).allSatisfy({ hashOf(x, seed: $0) == hashOf(y, seed: $0) }) {
                expectFailed("checkHashable: \(x) and \(y) always have one hash value \(message)")
            }
        }
    }
}

func checkHashableGroups<G: Collection>(_ groups: G, _ message: String = "", allowIncompleteHashing: Bool = false)
where G.Element: Collection, G.Element.Element: Hashable {
    var all: [G.Element.Element] = []
    var group: [Int] = []
    for (k, g) in groups.enumerated() {
        for x in g {
            all.append(x)
            group.append(k)
        }
    }
    checkHashable(all, equalityOracle: { group[$0] == group[$1] }, allowIncompleteHashing: allowIncompleteHashing, message)
}

struct MinimalHashableValue: Equatable, Hashable {
    static var timesEqualEqualWasCalled = 0
    static var timesHashIntoWasCalled = 0
    var value: Int
    var identity: Int
    init(_ value: Int) { self.value = value; self.identity = 0 }
    init(_ value: Int, identity: Int) { self.value = value; self.identity = identity }
    static func == (lhs: MinimalHashableValue, rhs: MinimalHashableValue) -> Bool {
        MinimalHashableValue.timesEqualEqualWasCalled += 1
        return lhs.value == rhs.value
    }
    func hash(into hasher: inout Hasher) {
        MinimalHashableValue.timesHashIntoWasCalled += 1
        hasher.combine(value)
    }
}

// Calls `body` with each order of `0..<size`.
func forAllPermutations(_ size: Int, _ body: ([Int]) -> Void) {
    var order = Array(0..<size)
    func place(_ k: Int) {
        if k == size { return body(order) }
        for i in k..<size {
            order.swapAt(k, i)
            place(k + 1)
            order.swapAt(k, i)
        }
    }
    place(0)
}

@inline(never)
func _blackHole<T>(_ value: T) {}

@inline(never)
func opaqueIdentity<T>(_ value: T) -> T { return value }

@inline(never)
func _opaqueIdentity<T>(_ value: T) -> T { return value }

@inline(never)
func getInt(_ value: Int) -> Int { return value }
@inline(never)
func getUInt(_ value: UInt) -> UInt { return value }
@inline(never)
func getInt8(_ value: Int8) -> Int8 { return value }
@inline(never)
func getInt16(_ value: Int16) -> Int16 { return value }
@inline(never)
func getInt32(_ value: Int32) -> Int32 { return value }
@inline(never)
func getInt64(_ value: Int64) -> Int64 { return value }
@inline(never)
func getUInt8(_ value: UInt8) -> UInt8 { return value }
@inline(never)
func getUInt16(_ value: UInt16) -> UInt16 { return value }
@inline(never)
func getUInt32(_ value: UInt32) -> UInt32 { return value }
@inline(never)
func getUInt64(_ value: UInt64) -> UInt64 { return value }
@inline(never)
func getBool(_ value: Bool) -> Bool { return value }
@inline(never)
func getFloat32(_ value: Float) -> Float { return value }
@inline(never)
func getFloat64(_ value: Double) -> Double { return value }
@inline(never)
func getDouble(_ value: Double) -> Double { return value }

func autoreleasepoolIfUnoptimizedReturnAutoreleased(invoking body: () -> Void) { body() }
func runAllTests() {}

struct OpaqueValue<Underlying> {
    var value: Underlying
    var identity: Int
    init(_ value: Underlying) { self.value = value; self.identity = 0 }
    init(_ value: Underlying, identity: Int) { self.value = value; self.identity = identity }
}

struct MinimalEquatableValue: Equatable {
    var value: Int
    var identity: Int
    init(_ value: Int) { self.value = value; self.identity = 0 }
    init(_ value: Int, identity: Int) { self.value = value; self.identity = identity }
    static func == (lhs: MinimalEquatableValue, rhs: MinimalEquatableValue) -> Bool { return lhs.value == rhs.value }
}

struct MinimalComparableValue: Equatable, Comparable {
    var value: Int
    var identity: Int
    init(_ value: Int) { self.value = value; self.identity = 0 }
    init(_ value: Int, identity: Int) { self.value = value; self.identity = identity }
    static func == (lhs: MinimalComparableValue, rhs: MinimalComparableValue) -> Bool { return lhs.value == rhs.value }
    static func < (lhs: MinimalComparableValue, rhs: MinimalComparableValue) -> Bool { return lhs.value < rhs.value }
}

final class LifetimeTracked {
    static var instances = 0
    static var nextSerialNumber = 0
    let value: Int
    var identity: Int
    var serialNumber: Int = 0
    init(_ value: Int, identity: Int = 0) {
        LifetimeTracked.instances += 1
        LifetimeTracked.nextSerialNumber += 1
        serialNumber = LifetimeTracked.nextSerialNumber
        self.value = value
        self.identity = identity
    }
    deinit { LifetimeTracked.instances -= 1 }
}

// (`expectEqualSequence([], xs)`)
func expectEqualSequence<T: Equatable>(_ expected: [T], _ actual: [T], _ message: String = "") {
    if expected != actual { expectFailed("expectEqualSequence: \(expected) and \(actual) \(message)") }
}
