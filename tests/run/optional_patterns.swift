// Optionals as patterns and as `.some`/`.none` values, double optionals,
// and `try` in a for-in sequence.
enum Color {
    case red, green, blue
}

final class Box {
    let n: Int
    init(_ n: Int) { self.n = n }
    deinit { print("free", n) }
}

func name(_ c: Color?) -> String {
    switch c {
    case .red?: return "red"
    case .some(.green): return "green"
    case let other?: return "other \(other)"
    case nil: return "none"
    }
}
print(name(.red), name(.green), name(.blue), name(nil))

func lookup(_ d: [String: Int?], _ k: String) -> Int?? {
    return d[k]
}
let table: [String: Int?] = ["a": 1, "b": nil]
for k in ["a", "b", "c"] {
    switch lookup(table, k) {
    case .some(.some(let v)): print(k, "value", v)
    case .some(.none): print(k, "explicit nil")
    case .none: print(k, "missing")
    }
}

var x: Int?? = nil
print(x == nil)
x = .some(nil)
print(x == nil)
x = .some(.some(3))
if case let y?? = x {
    print("unwrapped", y)
}
print(x)

let maybe: Int? = .none
if case .none = maybe {
    print("nothing")
}

func describe(_ b: Box?) {
    if case let box? = b, box.n > 1 {
        print("big box", box.n)
    } else if case .some(let box) = b {
        print("box", box.n)
    } else {
        print("no box")
    }
}
describe(Box(1))
describe(Box(2))
describe(nil)

struct Empty: Error {}

func numbers(_ n: Int) throws -> [Int] {
    if n < 0 {
        throw Empty()
    }
    var out: [Int] = []
    for i in 0..<n {
        out.append(i)
    }
    return out
}

func total(_ n: Int) throws -> Int {
    var sum = 0
    for v in try numbers(n) {
        sum += v
    }
    return sum
}
print(try total(4))
do {
    print(try total(-1))
} catch {
    print("caught")
}
