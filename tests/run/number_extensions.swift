// Extensions of numbers, `Bool` and `Character`.
extension Int {
    var squared: Int { return self * self }
    var isEven: Bool { return isMultiple(of: 2) }
    func times(_ f: (Int) -> Void) { for i in 0..<self { f(i) } }
    mutating func bump(by n: Int = 1) { self += n }
    static let answer = 42
    static var half: Int { return answer / 2 }
    static func parse(_ s: String) -> Int { return Int(s) ?? -1 }
    init(digits: [Int]) { self = digits.reduce(0) { $0 * 10 + $1 } }
    init(flag: Bool) { self.init(flag ? 1 : 0) }
    subscript(i: Int) -> Int { var n = self; for _ in 0..<i { n /= 10 }; return n % 10 }
    func isMultiple(_ n: Int) -> Bool { return self % n == 0 }
    enum Parity { case even, odd }
    var parity: Parity { return isEven ? .even : .odd }
    static func + (a: Int, b: Bool) -> Int { return a + (b ? 1 : 0) }
    func pair<T>(_ x: T) -> (Int, T) { return (self, x) }
}
extension Double {
    var half: Double { return self / 2 }
    func rounded(to places: Int) -> Double { var p = 1.0; for _ in 0..<places { p *= 10 }; return (self * p).rounded() / p }
    static let tau = 2 * Double.pi
    mutating func halve() { self /= 2 }
}
extension Bool {
    var int: Int { return self ? 1 : 0 }
    func implies(_ o: Bool) -> Bool { return !self || o }
    mutating func flip() { self = !self }
}
extension Character {
    var isVowel: Bool { return "aeiou".contains(self) }
    func repeated(_ n: Int) -> String { return String(repeating: String(self), count: n) }
}
extension UInt8 { var hex: String { return String(Int(self), radix: 16) }
    init(ascii2 c: Character) { self = c.asciiValue! } }
extension Float { var twice: Float { return self * 2 } }
extension Int64 { static let big: Int64 = 1 << 40
    var low: Int32 { return Int32(truncatingIfNeeded: self) } }
print(3.squared, 4.isEven, 7.isEven, Int.answer, Int.half, Int.parse("12"), Int.parse("x"))
5.times { print($0, terminator: " ") }
print()
var n = 5
n.bump(); n.bump(by: 10)
print(n, Int(digits: [1, 2, 3]), Int(flag: true), 9876[1], Int("44")!, Int(3.9))
print(6.isMultiple(3), 6.isMultiple(of: 4), 7.parity == .odd, 3 + true, 3.pair("x"))
print(3.0.half, 3.14159.rounded(to: 2), 2.5.rounded(), Double.tau, Double.pi)
var d = 9.0; d.halve(); print(d)
print(true.int, true.implies(false)); var b = false; b.flip(); print(b)
let v: Character = "e"
print(v.isVowel, v.repeated(3), v.isLetter)
print(UInt8(200).hex, UInt8(ascii2: "A"), Float(1.5).twice, Int64.big, Int64.big.low)
let arr = [1, 2, 3].map { $0.squared }
print(arr, arr[1].squared)
struct S { var k = 3 }
var s = S(); s.k.bump(); print(s.k)
var xs = [1, 2]; xs[0].bump(by: 5); print(xs)
let w: Int = .answer
print(w)
