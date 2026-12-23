func classify(_ n: Int) -> String {
    let s: String
    if n < 0 {
        s = "negative"
    } else if n == 0 {
        s = "zero"
    } else {
        s = "positive"
    }
    return s
}

func pick(_ n: Int) -> Int {
    var x: Int
    switch n {
    case 0:
        x = 10
    case 1:
        x = 20
    default:
        guard n > 1 else {
            return -1
        }
        x = n * 2
    }
    x += 1
    return x
}

func firstEven(_ xs: [Int]) -> Int {
    var found: Int
    found = -1
    for x in xs {
        if x % 2 == 0 {
            found = x
            break
        }
    }
    return found
}

class Box {
    var v: Int
    init(_ v: Int) { self.v = v }
}

func boxes(_ flag: Bool) -> Int {
    let b: Box
    var names: [String]
    if flag {
        b = Box(1)
        names = ["a"]
    } else {
        b = Box(2)
        names = ["b", "c"]
    }
    names.append("d")
    let f = { b.v + names.count }
    return f()
}

func early(_ n: Int) -> String {
    let label: String
    do {
        if n > 3 {
            throw E.big
        }
        label = "small"
    } catch {
        label = "big"
    }
    return label
}

enum E: Error {
    case big
}

func loopLocal() -> Int {
    var total = 0
    for i in 0..<3 {
        let sq: Int
        sq = i * i
        total += sq
    }
    return total
}

func neverReturns(_ n: Int) -> Int {
    let r: Int
    if n > 0 {
        r = n
    } else {
        fatalError("negative")
    }
    return r
}

func opt() -> Int {
    var maybe: Int?
    if maybe == nil {
        maybe = 4
    }
    return maybe ?? 0
}

func repeated() -> Int {
    var k: Int
    repeat {
        k = 7
    } while false
    return k
}

print(classify(-3), classify(0), classify(9))
print(pick(0), pick(1), pick(5), pick(-4))
print(firstEven([1, 3, 8, 5]))
print(boxes(true), boxes(false))
print(early(1), early(5))
print(loopLocal(), neverReturns(3), opt(), repeated())
