// A trailing closure is no argument for data parameters with a default.
func many(_ xs: Int, sep: String = "-", last: () -> String = { "." }) -> String { return "\(xs)" + sep + last() }
print(many(1) { "end" })
func first(_ s: String = "s", _ n: Int? = nil, f: (Int) -> Int) -> String { return s + "\(f(n ?? 1))" }
print(first { $0 + 1 }, first("a") { $0 + 2 }, first("b", 4) { $0 })
struct K { var n: Int; init(a: Int = 1, b: [Int] = [], go: () -> Int) { n = a + b.count + go() }
    func m(_ a: Double = 2, go: () -> Int = { 0 }) -> Double { return a + Double(go()) } }
print(K { 5 }.n, K(b: [1]) { 5 }.n, K(a: 2) { 1 }.m { 3 })
