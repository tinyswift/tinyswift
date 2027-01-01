// Methods as the closure of `map` on an optional, and `Int?(3)`.
struct I {
    func q(_ t: Int) -> Int { t + 1 }
    func b(_ t: Int?) -> Int? { t.map { self.q($0) } }
    func c(_ t: [Int]) -> [Int] { t.map(q) }
    func e<T, U>(_ t: T, _ f: (T) throws -> U) rethrows -> U { try f(t) }
    func d(_ t: Int) -> Int { e(t, q) }
}
print(I().b(1) ?? 0, I().c([1]), I().d(2), Optional(3).map(I().q) ?? 0)
print(Optional<Int>(3) as Any, Int?.none as Any, Int?.some(2) as Any)
print(Int?(4) as Any, [Int?(1), nil].count, Optional<String>("x") ?? "")
let A = true
print(A ? (1) : 2, A ?(3) : 4)
