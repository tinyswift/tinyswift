// `if` and `switch` as expressions: what a variable starts with, what is
// assigned or returned, and all of a body.
enum Shape {
    case circle(Double)
    case square(side: Double)
    case none
}
struct Oops: Error {}

func area(_ s: Shape) -> Double {
    switch s {
    case .circle(let r): 3 * r * r
    case .square(side: let a) where a > 100: fatalError("too big")
    case .square(let a): a * a
    case .none: 0
    }
}
func sign(_ n: Int) -> String {
    if n < 0 { "minus" } else if n == 0 { "zero" } else { "plus" }
}
func checked(_ n: Int?) throws -> Int {
    let v = if let n, n > 0 { n } else { throw Oops() }
    return switch v { case 1: 10 default: v }
}

let mode = if CommandLine.arguments.count > 50 { "many" } else { "few" }
let size: Double = switch mode { case "few": 1 default: 2 }
func shown() -> String { mode + " \(size)" }
print(area(.circle(2)), area(.square(side: 3)), area(.none), sign(-3), sign(0), sign(9), shown())
print((try? checked(1)) ?? -1, (try? checked(7)) ?? -1, (try? checked(nil)) ?? -1)

class Item {
    let name: String
    init(_ name: String) { self.name = name }
    deinit { print("bye", name) }
}
struct Holder {
    var item: Item?
    var text = ""
    var state: String {
        if let item { item.name } else { "empty" }
    }
    mutating func set(_ n: Int) {
        item = if n == 0 { nil } else { Item("item\(n)") }
        let more = switch n {
        case 0: "-"
        case 1...3: if n == 2 { "two" } else { "few" }
        default: "many"
        }
        text += more
    }
}

func use() {
    var h = Holder()
    for n in [2, 0, 3, 9] {
        h.set(n)
        print(h.state, h.text)
    }
    let x: Int? = 5
    if let x = x {
        // The `x` inside is the one outside.
        let y = x
        do {
            let x = if y > 3 { x + 1 } else { x }
            print(x)
        }
    }
    var list = if h.text.isEmpty { [Int]() } else { [1, 2] }
    list.append(3)
    let optional: Int? = if list.count > 5 { 1 } else { nil }
    let words = list.map { if $0 == 2 { "two" } else { "\($0)" } }
    let doubled = list.map { n -> Double in
        switch n {
        case 1: 0.5
        default: Double(n)
        }
    }
    list.forEach { if $0 > 2 { print("big", $0) } else { print("small", $0) } }
    print(list, optional ?? -1, words, doubled)
    let first = if let item = h.item { item } else { Item("other") }
    print(first.name)
}
use()

// Closures without a result, and a branch that never returns.
let say = { (n: Int) in if n > 1 { print("many") } else { print("one") } }
say(1)
say(2)
func positive(_ n: Int) -> Int {
    let x = if n > 0 { n } else { fatalError("negative") }
    return x
}
func larger<T: Comparable>(_ a: T, _ b: T) -> T {
    let most = if a < b { b } else { a }
    return most
}
enum Pick { case a(Int), b(Int), c }
func number(_ p: Pick) -> Int {
    let v = switch p {
    case .a(let n), .b(let n): n
    case .c: 0
    }
    return v
}
let z = 3, y = if size > 1 { "big" } else { "small" }, u: Double = if z > 5 { 1.5 } else { 2 }
print(positive(4), larger(2, 9), larger("b", "a"), number(.a(4)), number(.b(5)), number(.c), y, u)
