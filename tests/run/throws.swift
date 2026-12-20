enum ParseError: Error {
    case empty
    case badChar(Character)
    case tooLong(Int)
}

struct Limit: Error {
    let max: Int
}

class Resource {
    let name: String
    init(name: String) { self.name = name }
    deinit { print("free \(name)") }
}

func parseDigit(_ c: Character) throws(ParseError) -> Int {
    switch c {
    case "0": return 0
    case "1": return 1
    case "2": return 2
    case "3": return 3
    default: throw ParseError.badChar(c)
    }
}

func parse(_ s: String) throws -> Int {
    if s.isEmpty {
        throw ParseError.empty
    }
    if s.count > 4 {
        throw ParseError.tooLong(s.count)
    }
    let r = Resource(name: s)
    var n = 0
    for c in s {
        let d = try parseDigit(c)
        n = n * 4 + d
    }
    print("parsed \(r.name)")
    return n
}

func describe(_ s: String) {
    do {
        let v = try parse(s)
        print("ok \(v)")
    } catch ParseError.empty {
        print("empty input")
    } catch ParseError.badChar(let c) where c == "x" {
        print("x is not allowed")
    } catch ParseError.badChar(let c) {
        print("bad char \(c)")
    } catch let e as ParseError {
        print("other parse error \(e)")
    } catch {
        print("unknown \(error)")
    }
}

describe("123")
describe("")
describe("1x")
describe("19")
describe("12345")

func checked(_ n: Int) throws -> Int {
    defer { print("leaving checked(\(n))") }
    if n > 10 {
        throw Limit(max: 10)
    }
    return n * 2
}

func sum(_ xs: [Int]) throws -> Int {
    var total = 0
    for x in xs {
        total += try checked(x)
    }
    return total
}

do {
    let a = try sum([1, 2, 3])
    print("sum \(a)")
    let b = try sum([4, 20, 5])
    print("unreachable \(b)")
} catch let e as Limit {
    print("limit \(e.max)")
} catch {
    print("other")
}

let maybe: Int? = try? checked(3)
let nothing: Int? = try? checked(30)
print(maybe ?? -1, nothing ?? -1)
let forced: Int = try! checked(4)
print("forced \(forced)")

func rethrowing(_ s: String) throws -> Int {
    do {
        return try parse(s)
    } catch ParseError.empty {
        return 0
    }
}

for s in ["", "21", "9"] {
    do {
        let v = try rethrowing(s)
        print("rethrowing \(v)")
    } catch {
        print("propagated \(error)")
    }
}

var attempts = 0
outer: for i in 0..<5 {
    do {
        attempts += 1
        if i == 2 {
            throw ParseError.tooLong(i)
        }
    } catch {
        print("break at \(i)")
        break outer
    }
}
print("attempts \(attempts)")

func validate(_ x: Int) throws {
    if x < 0 {
        throw Limit(max: 0)
    }
}

do {
    try validate(1)
    print("valid")
    try validate(-1)
    print("unreachable")
} catch is Limit {
    print("caught Limit")
}
