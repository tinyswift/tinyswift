struct Money: Equatable { var cents: Int; var code: Code; struct Code: Equatable { var s: String; static let eur = Code(s: "EUR"), usd = Code(s: "USD") }
    static func + (a: Money, b: Money) -> Money { Money(cents: a.cents + b.cents, code: a.code) } }
struct Box<U: Unit> { var v: Int; let u: U; static func + (a: Box<U>, b: Box<U>) -> Box<U> { Box(v: a.v + b.v, u: a.u) } }
class Unit { let s: String; init(_ s: String) { self.s = s } }
final class Mass: Unit { static let grams = Mass("g") }
func total(_ xs: [Box<Mass>]) -> Box<Mass> { xs.reduce(Box(v: 0, u: .grams), +) }
print(total([Box(v: 1, u: .grams), Box(v: 2, u: .grams)]).v)
let m: [Box<Mass>] = [Box(v: 4, u: .grams)]
let all: Box<Mass> = m.reduce(Box(v: 1, u: .grams)) { $0 + $1 }
print(all.v, all.u.s)
