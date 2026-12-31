// Swift's protocols for numbers, for programs with types of their own that
// conform to one (`ARITHMETIC` in stdlib.rs).
protocol AdditiveArithmetic: Equatable {
    static var zero: Self { get }
    static func + (lhs: Self, rhs: Self) -> Self
    static func - (lhs: Self, rhs: Self) -> Self
    static func += (lhs: inout Self, rhs: Self)
    static func -= (lhs: inout Self, rhs: Self)
}
extension AdditiveArithmetic {
    static func += (lhs: inout Self, rhs: Self) {
        lhs = lhs + rhs
    }
    static func -= (lhs: inout Self, rhs: Self) {
        lhs = lhs - rhs
    }
}
extension AdditiveArithmetic where Self: ExpressibleByIntegerLiteral {
    static var zero: Self {
        return 0
    }
}
protocol Numeric: AdditiveArithmetic, ExpressibleByIntegerLiteral {
    associatedtype Magnitude
    var magnitude: Magnitude { get }
    static func * (lhs: Self, rhs: Self) -> Self
    static func *= (lhs: inout Self, rhs: Self)
}
protocol SignedNumeric: Numeric {
    static prefix func - (operand: Self) -> Self
    mutating func negate()
}
extension SignedNumeric {
    static prefix func - (operand: Self) -> Self {
        return 0 - operand
    }
    mutating func negate() {
        self = 0 - self
    }
}
