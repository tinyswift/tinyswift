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

func expectUnreachable(_ message: String = "") {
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

func expectEqualSequence<T: Equatable>(_ expected: [T], _ actual: [T], _ message: String = "") {
    if expected != actual { expectFailed("expectEqualSequence: \(expected) and \(actual) \(message)") }
}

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
