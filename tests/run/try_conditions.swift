// 'try' in later if/guard conditions: each runs once the conditions before
// it hold.
enum E: Error { case bad }
func parse(_ s: String) throws -> Int {
    guard let v = Int(s) else { throw E.bad }
    return v
}
func half(_ n: Int) throws -> Int? {
    if n < 0 { throw E.bad }
    return n % 2 == 0 ? n / 2 : nil
}
func f(_ a: String?) throws -> String {
    if let s = a, let n = try half(parse(s)) {
        return "half \(n)"
    } else if let s = a, try parse(s) > 100 {
        return "big"
    } else {
        return "other"
    }
}
func g(_ a: String?) throws -> Int {
    guard let s = a, let n = try half(try parse(s)), n > 1 else {
        return -1
    }
    return n
}
func h(_ a: [String]) -> Int {
    var total = 0
    for x in a {
        if !x.isEmpty, let v = try? parse(x) {
            total += v
        }
    }
    return total
}
print(try f("10"), try f("101"), try f("7"), try f(nil))
print(try g("8"), try g("2"), try g(nil), h(["1", "x", "", "5"]))
do {
    print(try f("-4"))
} catch {
    print("caught", error)
}
