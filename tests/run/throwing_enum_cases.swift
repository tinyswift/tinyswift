// Enum cases with values that may throw.
enum Reply {
    case text(String, Int)
    case empty
}

struct Outer {
    enum Inner {
        case one(Int)
    }
}

func number(_ s: String) throws -> Int {
    guard let n = Int(s) else {
        throw ParseFailure()
    }
    return n
}

struct ParseFailure: Error {}

for s in ["7", "x"] {
    do {
        let r = try Reply.text("n" + s, number(s))
        let i = try Outer.Inner.one(number(s) + 1)
        print(r, i)
    } catch {
        print("no number in", s)
    }
    if let r = try? Reply.text(s, number(s)) {
        print(r)
    }
}
