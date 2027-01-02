// Functions with several parameters, given the parts of one tuple.
let pairs = [(1, "a"), (2, "b")]
func show(_ n: Int, _ s: String) -> String { "\(n)\(s)" }
print(pairs.map(show))
func add(_ a: Int, _ b: Int) -> Int { a + b }
func named(x: Int, y: Int) -> Int { x * y }
func named(x: Int, s: String) -> String { s + String(x) }
func show2(_ k: String, _ v: Int) -> String { k + String(v) }
func bad(_ a: Int, _ b: Int) throws -> Int { if b == 4 { throw E.no }; return a - b }
enum E: Error { case no }
print(zip([1, 2], [3, 4]).map(add), zip([1, 2], [3, 4]).map(+), ["k": 2].map(show2))
print(zip([1, 2], [3, 4]).map(named), pairs.map(named))
let g = add
print(zip([1, 2], [3, 4]).map(g), zip([1, 2], [5, 4]).filter(<).count)
func outer() -> [Int] {
    let k = 100
    func inner(_ a: Int, _ b: Int) -> Int { a * b + k }
    return zip([1, 2], [3, 4]).map(inner)
}
print(outer())
do { print(try zip([1, 2], [3, 4]).map(bad)) } catch { print("caught", error) }
zip([1, 2], ["x", "y"]).forEach { print($0, $1) }
func say(_ a: Int, _ b: String) { print(b, a) }
zip([1, 2], ["x", "y"]).forEach(say)
struct Acc { var k: Int; func go(_ a: Int, _ b: Int) -> Int { a + b + k }; func all() -> [Int] { zip([1], [2]).map(go) } }
print(Acc(k: 5).all(), zip([1], [2]).map(Acc(k: 7).go))
func each<T, R>(_ x: T, _ f: (T) -> R) -> R { f(x) }
print(each((1, 2), add))
func whole(_ p: (Int, Int)) -> Int { p.0 - p.1 }
print(each((1, 2), whole), pairs.sorted { $0.0 > $1.0 }.map(show))
print((1...3).lazy.map { ($0, $0) }.map(add).reduce(0, +))
