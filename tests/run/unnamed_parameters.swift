// Parameters that the body doesn't name.
protocol Handler {
    func handle(_: Int, _ text: String) -> String
}

struct Quiet: Handler {
    func handle(_: Int, _: String) -> String {
        return "quiet"
    }
}

struct Loud: Handler {
    func handle(_ n: Int, _ text: String) -> String {
        return String(repeating: text, count: n)
    }
}

final class Token {
    deinit {
        print("released")
    }
}

func first(_ a: Int, _: Int, ignoring _: Token) -> Int {
    return a
}

struct Meters {
    let value: Double

    init(_ value: Double, rounded _: Bool) {
        self.value = value
    }

    subscript(_ i: Int) -> Int {
        return i * 2
    }
}

let handlers: [any Handler] = [Quiet(), Loud()]
for h in handlers {
    print(h.handle(2, "hey "))
}
let one = first(1, 2, ignoring: Token())
print(one)
print(Meters(2.5, rounded: true).value, Meters(1, rounded: false)[4])
