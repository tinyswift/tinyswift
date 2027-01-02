// Operators and functions of one's own numbers next to those of `Int`.
struct Fraction: Comparable, SignedNumeric, CustomStringConvertible {
    var top: Int
    var bottom: Int
    init(_ top: Int, _ bottom: Int = 1) {
        (self.top, self.bottom) = (top, bottom)
    }
    init(integerLiteral value: Int) { self.init(value) }
    init?<I: BinaryInteger>(exactly source: I) {
        guard let value = Int(exactly: source) else { return nil }
        self.init(value)
    }
    var magnitude: Fraction { Fraction(abs(top), bottom) }
    static func + (a: Fraction, b: Fraction) -> Fraction {
        Fraction(a.top * b.bottom + b.top * a.bottom, a.bottom * b.bottom)
    }
    static func - (a: Fraction, b: Fraction) -> Fraction { a + -b }
    static func * (a: Fraction, b: Fraction) -> Fraction { Fraction(a.top * b.top, a.bottom * b.bottom) }
    static func *= (a: inout Fraction, b: Fraction) { a = a * b }
    static prefix func - (a: Fraction) -> Fraction { Fraction(-a.top, a.bottom) }
    static func < (a: Fraction, b: Fraction) -> Bool { a.top * b.bottom < b.top * a.bottom }
    var percent: Int { top * 100 / bottom }
    var description: String { "\(top)/\(bottom)" }
}

print(abs(Fraction(-3, 4)), abs(Fraction(1, 2)), Fraction(1, 2) * 3 + 1, Fraction(3, 4).percent)
print([Fraction(1, 2), 3, Fraction(-2, 6)].sorted(), Fraction(1, 3) < 1)

struct Field<Root> {
    let name: String
    let set: (inout Root, Int) -> Void
    init(_ name: String, _ path: WritableKeyPath<Root, Int>) {
        self.name = name
        set = { root, value in root[keyPath: path] = value }
    }
}
let fields: [Field<Fraction>] = [.init("top", \.top), .init("bottom", \.bottom)]
var changed = Fraction(0)
for (i, field) in fields.enumerated() {
    field.set(&changed, i + 5)
    print(field.name, changed)
}
