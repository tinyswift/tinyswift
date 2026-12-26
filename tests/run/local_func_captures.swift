// Local functions use the variables of the functions around them.
struct Token: ~Copyable {
    var n: Int
    mutating func bump() { n += 1 }
    consuming func close() { print("close", n) }
    deinit { print("deinit", n) }
}
func apply(_ f: () -> Void) { f() }
func twice(_ f: @escaping (Int) -> Int) -> (Int) -> Int { return { f(f($0)) } }
func basics() {
    let base = 5
    var total = 0
    let name = "n" + "ame"
    func add(_ k: Int) { total += k * base }
    func show(prefix: String = "> ") { print(prefix + name, total) }
    add(1); add(2)
    show(); show(prefix: "* ")
    func fact(_ n: Int) -> Int { total += 1; return n < 2 ? 1 : n * fact(n - 1) }
    print(fact(5), total)
    [1, 2, 3].forEach(add)
    show()
    print([1, 2].map(fact))
    let add10 = twice { x in add(x); return x + 10 }
    print(add10(1), total)
    func outer(_ k: Int) -> Int {
        let own = k * 2
        func inner(_ j: Int) -> Int { total += 1; return own + j + base }
        return inner(1) + inner(2)
    }
    print(outer(3), total)
}
func change(_ x: inout Int, _ s: inout [String]) {
    func bump() { x += 1; s.append("b\(x)") }
    bump(); bump()
    apply(bump)
    apply { bump() }
}
func evenOdd() {
    var calls = 0
    func walk(_ n: Int, _ f: (Int) -> Void) { if n == 0 { return }; f(n); calls += 1; walk(n - 1) { k in f(k); if k == 1 { walk(0, f) } } }
    walk(3) { print("walk", $0) }
    print(calls)
}
struct Counter {
    var n = 0
    mutating func run() { func step() { n += 2 }; step(); step() }
    func total() -> Int { func twice() -> Int { return n * 2 }; return twice() }
}
final class Box {
    var v = 1
    func grow() { func g() { v *= 3 }; g(); g(); let later = g; later() }
    static let k = 4
    static func s() -> Int { func q() -> Int { return k + 1 }; return q() }
}
enum Bad: Error { case no(Int) }
func failing() {
    var seen = [Int]()
    func check(_ n: Int) throws -> Int { seen.append(n); if n > 2 { throw Bad.no(n) }; return n }
    do { print(try check(1)); print(try check(5)) } catch { print("caught", seen) }
}
func tokens() {
    var t = Token(n: 1)
    let u = Token(n: 50)
    func use() { t.bump(); print(t.n, u.n) }
    use(); use()
    t.close()
    u.close()
    var v = Token(n: 2)
    func value() { v.bump(); print(v.n) }
    apply(value)
    print(v.n)
}
func generic<T>(_ x: T, _ n: Int) -> [T] {
    var out: [T] = []
    func put() { if out.count < n { out.append(x); put() } }
    put()
    return out
}
func late() {
    let x: Int
    func get() -> Int { return 7 }
    x = get()
    let run = { func deep() -> Int { return x + 1 }; print(deep()) }
    run()
}
basics()
var a = 1
var b: [String] = []
change(&a, &b); print(a, b)
evenOdd()
var c = Counter(); c.run(); print(c.n, c.total())
let bx = Box(); bx.grow(); print(bx.v, Box.s())
failing()
tokens()
print(generic("z", 3))
late()
for i in 0..<2 { var q = i; func inc() { q += 1 }; inc(); print(q) }
