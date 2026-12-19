struct Money: CustomStringConvertible {
    var cents: Int

    var description: String {
        let dollars = cents / 100
        let rest = cents % 100
        return "$\(dollars).\(rest < 10 ? "0" : "")\(rest)"
    }
}

enum Suit: CustomStringConvertible {
    case hearts, spades

    var description: String {
        switch self {
        case .hearts: return "♥"
        case .spades: return "♠"
        }
    }
}

struct Card: CustomStringConvertible {
    let rank: Int
    let suit: Suit
    let description: String
}

class Animal: CustomStringConvertible {
    var name: String

    init(name: String) {
        self.name = name
    }

    var description: String {
        return "Animal(\(name))"
    }
}

class Dog: Animal {
    override var description: String {
        return "Dog(\(name))"
    }
}

struct Wallet {
    var total: Money
}

let m = Money(cents: 1205)
print(m)
print("Total: \(m)")
print([m, Money(cents: 7)])
print(Suit.hearts, [Suit.spades])
print(Card(rank: 10, suit: .spades, description: "10♠"))
let pets: [Animal] = [Animal(name: "generic"), Dog(name: "Rex")]
for p in pets {
    print(p)
}
print(Wallet(total: Money(cents: 99)))
let maybe: Money? = Money(cents: 100)
print(maybe!)
