// Implicit members that name static properties and methods of structs and
// classes, and operators whose operands have different types.
struct Money: Comparable, CustomStringConvertible {
    let cents: Int
    static var zero: Money {
        return Money(cents: 0)
    }
    static let unit = Money(cents: 100)
    static func dollars(_ n: Int) -> Money {
        return Money(cents: n * 100)
    }
    static func + (a: Money, b: Money) -> Money {
        return Money(cents: a.cents + b.cents)
    }
    static func * (a: Money, n: Int) -> Money {
        return Money(cents: a.cents * n)
    }
    static func < (a: Money, b: Money) -> Bool {
        return a.cents < b.cents
    }
    var description: String {
        return "$\(cents / 100).\(cents % 100 < 10 ? "0" : "")\(cents % 100)"
    }
}

func * (n: Int, m: Money) -> Money {
    return m * n
}

class Palette {
    let name: String
    init(name: String) {
        self.name = name
    }
    static let standard = Palette(name: "standard")
    static func named(_ name: String) -> Palette {
        return Palette(name: name)
    }
}

func describe(_ p: Palette) -> String {
    return p.name
}

var total: Money = .zero
total = total + .dollars(3)
total = total + Money.unit * 2
print(total, total > .dollars(4), total == .zero)
print(3 * Money(cents: 5), Money.unit * 3 < .dollars(4))
print(describe(.standard), describe(.named("warm")))
let maybe: Money? = .unit
let money: Money = maybe ?? .zero
print(money)
