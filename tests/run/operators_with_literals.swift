// A literal next to a value that could take it, where an operator takes what
// the literal is by itself, and values that a key path tells.
struct Path: ExpressibleByStringLiteral {
    var parts: [String]

    init(stringLiteral text: String) {
        parts = text.split(separator: "/").map(String.init)
    }

    static func / (path: Path, name: String) -> Path {
        var path = path
        path.parts.append(name)
        return path
    }
}

struct Money: ExpressibleByIntegerLiteral {
    var cents: Int

    init(integerLiteral value: Int) {
        cents = value * 100
    }

    static func * (money: Money, times: Int) -> Money {
        var money = money
        money.cents *= times
        return money
    }

    static func + (a: Money, b: Money) -> Money {
        var sum = a
        sum.cents += b.cents
        return sum
    }
}

let base: Path = "usr/local"
let tools: Path = base / "bin" / "swift"
print(tools.parts)
let price: Money = 3
print((price * 2).cents, (price + 1).cents, (2 + price).cents)

struct Person {
    var name = ""
    var tags: Set<String> = []
    var size = 0.0
    var nick: String? = "x"
}

func set<T, V>(_ value: inout T, _ path: WritableKeyPath<T, V>, to new: V) {
    value[keyPath: path] = new
}

var p = Person()
set(&p, \.name, to: "Ann")
set(&p, \.tags, to: ["a", "b"])
set(&p, \.size, to: 2)
set(&p, \Person.nick, to: nil)
print(p.name, p.tags.sorted(), p.size, p.nick == nil)
