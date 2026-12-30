// `inout` parameters of function types: closures and functions change the
// variable that they are given.
let words = ["pear", "fig", "plum", "apple", "fig"]
let counts = words.reduce(into: [String: Int]()) { $0[$1, default: 0] += 1 }
print(counts.sorted { $0.key < $1.key }.map { "\($0.key)=\($0.value)" })
print([1, 2, 3].reduce(into: 0) { $0 += $1 })
let squares: [Int] = [1, 2, 3].reduce(into: []) { (out: inout [Int], n: Int) in out.insert(n * n, at: 0) }
print(squares)
print("hello".reduce(into: "") { text, c in text = String(c) + text })
let ages = ["Ann": 30, "Bob": 41]
print(ages.reduce(into: 0) { $0 += $1.value })

func twice(_ x: inout Int, _ f: (inout Int) -> Void) {
    f(&x)
    f(&x)
}
var n = 3
twice(&n) { $0 *= 2 }
print(n)
func bump(_ x: inout Int) { x += 1 }
twice(&n, bump)
print(n)

struct Point { var x = 0, y = 0 }
func edited<T>(_ value: T, _ change: (inout T) throws -> Void) rethrows -> T {
    var copy = value
    try change(&copy)
    return copy
}
let p = edited(Point(x: 1, y: 2)) { $0.x = 5; $0.y += $0.x }
print(p.x, p.y)
print(edited("ab") { $0 += "c" }, edited([3, 1, 2]) { $0.sort() })

// Two of them, a result, and one stored in a variable.
let exchange: (inout String, inout String) -> Bool = { a, b in
    let t = a
    a = b
    b = t
    return a < b
}
var pair = ["x", "y"], left = "l", right = "r"
print(exchange(&left, &right), left, right)
print(exchange(&pair[0], &left), pair, left)
var step: (inout Int, Int) -> Int = { total, k in total += k; return total * 10 }
var sum = 1
print(step(&sum, 4), sum)

struct Failure: Error {}
var kept = [1]
do {
    kept = try edited(kept) { xs in
        xs.append(2)
        if xs.count > 1 { throw Failure() }
    }
} catch {
    print("failed", kept)
}

// Objects are released as they are replaced.
final class Item {
    let id: Int
    init(_ id: Int) { self.id = id }
    deinit { print("free", id) }
}
struct Holder { var item: Item? = Item(1), others: [Item] = [] }
var holder = Holder()
let replace: (inout Holder, Int) -> Void = { h, id in
    h.others.append(Item(id + 10))
    h.item = Item(id)
}
replace(&holder, 2)
replace(&holder, 3)
print(holder.item!.id, holder.others.map { $0.id })
let clear: (inout Item?) -> Item? = { slot in
    let old = slot
    slot = nil
    return old
}
func cleared() {
    let old = clear(&holder.item)
    print(old?.id ?? 0, holder.item == nil)
}
cleared()
let operations: [String: (inout Double) -> Void] = ["half": { $0 /= 2 }, "square": { $0 = $0 * $0 }]
var value = 6.0
operations["square"]!(&value)
operations["half"]?(&value)
print(value)
func local() -> [Int] {
    var out: [Int] = []
    func add(_ xs: inout [Int], _ k: Int) { xs.append(k) }
    let f: (inout [Int], Int) -> Void = add
    f(&out, 1)
    f(&out, 2)
    return out
}
print(local())

// A value that cannot be copied is lent and given back.
struct Token: ~Copyable {
    var uses: Int
    init(uses: Int) { self.uses = uses }
    consuming func close() { print("closed after", uses) }
}
func using(_ token: inout Token, _ body: (inout Token) -> Void) { body(&token) }
func spend() {
    var token = Token(uses: 0)
    using(&token) { $0.uses += 2 }
    using(&token) { t in
        t.close()
        t = Token(uses: 7)
    }
    token.close()
}
spend()
let both: (Int, (inout Int) -> Void) = (4, { $0 += 1 })
var counted = both.0
both.1(&counted)
print(counted)
