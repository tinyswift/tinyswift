// Calls that never return end a function, and `defer` sees what is
// initialized after it.
enum Kind {
    case small, large
}

func unreachable() -> Never {
    fatalError("unreachable")
}

func name(_ k: Int) -> String {
    switch k {
    case 0:
        return "zero"
    case 1:
        return "one"
    default:
        unreachable()
    }
}

func pick(_ k: Int) -> Kind {
    let kind: Kind
    if k < 10 {
        kind = .small
    } else if k < 100 {
        kind = .large
    } else {
        fatalError("too large")
    }
    return kind
}

func positive(_ n: Int) -> Int {
    guard n > 0 else {
        unreachable()
    }
    return n
}

struct Parser {
    let missing: (Int) -> String = { _ in fatalError() }
    let found: (Int) -> String = { "at \($0)" }

    func todo() -> Int {
        fatalError()
    }

    var later: String {
        fatalError("later")
    }
}

func log() -> Int {
    let n: Int
    defer {
        print("leaving with", n)
    }
    n = 4
    print("n is", n)
    return n * 2
}

print(name(0), name(1), pick(3), pick(30), positive(5))
print(Parser().found(3))
print(log())
