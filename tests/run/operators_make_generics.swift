// The first operand of an operator says what a generic type is that the
// second one makes, and numbers as Unicode scalars.
protocol Currency {
    static var code: String { get }
}
enum USD: Currency { static let code = "USD" }
enum EUR: Currency { static let code = "EUR" }

struct Money<C: Currency>: Equatable, CustomStringConvertible {
    var cents: Int
    static func + (a: Self, b: Self) -> Self { .init(cents: a.cents + b.cents) }
    static prefix func - (a: Self) -> Self { .init(cents: -a.cents) }
    var description: String { "\(cents) \(C.code)" }
}
print(Money<USD>(cents: 1005) + Money(cents: 20), Money<EUR>(cents: 3))
print(Money<EUR>(cents: 5) == Money(cents: 5), -Money<USD>(cents: 1))

enum Chain<T> {
    case end
    indirect case link(T, Chain)
    static func + (a: T, b: Chain) -> Chain { .link(a, b) }
    var count: Int {
        if case .link(_, let rest) = self { return rest.count + 1 }
        return 0
    }
}
print((1 + Chain<Int>.link(2, .end)).count)

print(Character(UnicodeScalar(66)), Character(Unicode.Scalar(0x61)), String(UnicodeScalar(67)))
let omega: Character = Character(UnicodeScalar(0x3A9)!)
let a: Unicode.Scalar = UnicodeScalar(65)
print(omega, a, UnicodeScalar(0x3A9 as UInt32) == nil)
