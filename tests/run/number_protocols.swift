// Extensions of the library's protocols for numbers.
extension BinaryInteger {
    var isEven: Bool { self % 2 == 0 }
    func power(_ n: Int) -> Self {
        var r: Self = 1
        for _ in 0..<n {
            r *= self
        }
        return r
    }
}
extension FloatingPoint {
    static var two: Self { 2 }
    func half() -> Self { self / 2 }
}
extension BinaryFloatingPoint {
    var asInt: Int { Int(self) }
}
extension Numeric {
    func squared() -> Self { self * self }
}
extension FixedWidthInteger {
    static var bits: Int { Self.bitWidth }
    static var top: Self { .max }
    static var bottom: Self { Self.min }
    var binary: String { String(self, radix: 2) }
}
extension SignedInteger {
    var opposite: Self { -self }
}
extension UnsignedInteger {
    var isBig: Bool { self > 200 }
}
extension Comparable {
    func clamped(to r: ClosedRange<Self>) -> Self { min(max(self, r.lowerBound), r.upperBound) }
}
extension AdditiveArithmetic {
    func plusZero() -> Self { self + .zero }
}
print(4.isEven, UInt8(3).isEven, 2.power(10), Int64(3).power(3))
print(3.0.half(), Float(5).half(), 2.7.asInt, 4.squared(), 1.5.squared())
print(10.binary, UInt8.bits, Int8.top, Int16.bottom, 5.opposite, UInt8(201).isBig)
print(15.clamped(to: 0...10), "m".clamped(to: "a"..."f"), Double.two, 3.plusZero())

// Generic code uses them for whatever it is called with.
func check<T: BinaryInteger>(_ x: T) -> Bool {
    return x.isEven && x.power(2) > x
}
print(check(4), check(UInt16(7)))
func average<T: FloatingPoint>(_ x: T) -> T {
    return x.half() + T.two
}
print(average(1.0), average(Float(3)))

// Types of a program can conform to the simpler ones.
struct Vector: AdditiveArithmetic {
    var x: Int
    var y: Int
    static var zero: Vector { Vector(x: 0, y: 0) }
    static func + (a: Vector, b: Vector) -> Vector { Vector(x: a.x + b.x, y: a.y + b.y) }
    static func - (a: Vector, b: Vector) -> Vector { Vector(x: a.x - b.x, y: a.y - b.y) }
}
print(Vector(x: 1, y: 2).plusZero().y)

extension Sequence where Element: AdditiveArithmetic {
    func total() -> Element { reduce(.zero, +) }
}
extension Sequence where Element: BinaryInteger {
    func evens() -> [Element] { filter { $0.isEven } }
}
print([1, 2, 3].total(), [1.5, 2].total(), [1, 2, 4].evens(), (1...6).evens())

// A protocol that refines one.
protocol Counter: FixedWidthInteger {
    var unit: String { get }
}
extension Int: Counter {
    var unit: String { "things" }
}
extension Counter {
    func text() -> String { "\(self) \(unit)" }
}
print(7.text())
