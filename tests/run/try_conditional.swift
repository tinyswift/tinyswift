// `try` where a part is evaluated only sometimes: `&&`, `||`, `??`, `?:`.
struct Bad: Error {}
func pos(_ x: Int) throws -> Bool {
    if x < 0 { throw Bad() }
    return x > 0
}
func half(_ x: Int) throws -> Int? {
    if x < 0 { throw Bad() }
    return x % 2 == 0 ? x / 2 : nil
}
func run(_ x: Int, _ flag: Bool) throws -> String {
    let a = flag && (try pos(x))
    let b = flag || (try pos(x))
    let c = try half(x) ?? -1
    let d: Int = (try half(4)) ?? (try half(x)) ?? 0
    let e = flag ? (try half(x) ?? 7) : x * 100
    return "\(a) \(b) \(c) \(d) \(e)"
}
for (x, f) in [(3, true), (4, false), (-1, false), (-1, true)] {
    do {
        print(try run(x, f))
    } catch {
        print("error for", x, f)
    }
}
func countdown(_ x: Int) throws -> [Int] {
    var out: [Int] = []
    var n = x
    while n > 0 {
        out.append(n > 2 ? (try half(n * 2) ?? 0) : n)
        n -= 1
    }
    return out
}
print(try countdown(4))
