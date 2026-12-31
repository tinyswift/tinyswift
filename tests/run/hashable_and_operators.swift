enum L: Int { case a, b }
struct S { var l: L? = nil }
let z: AnyHashable = 1
let l: L? = .a
print(l == .a, l != nil, S(l: .b).l == .b)
print([L.a: 1].count, z)
struct Q: Equatable { var x = 1; static func == (a: Q, b: Q) -> Bool { a.x == b.x } }
let d: [Int: Bool]? = [1: true]
print(d == nil, Q() == Q())
print(z == AnyHashable(1), z == AnyHashable("1"))
let xs = [3, 4]; let open = [true, false]
print(xs.indices.contains { xs[$0] == 4 })
print(xs.indices.contains { !open[$0] })
print(xs.indices.contains { !open[$0] && !(xs[$0] == 3) })
func f(_ xs: [Int]) -> Bool { let open = xs.map { $0 == 3 }; let own = xs.indices.contains { !open[$0] && !(xs[$0] == 3) }; return own }
print(f(xs))
print(Set([1, 2]).contains { $0 > 1 }, (1...4).contains(where: { $0 == 9 }), Set([4]).contains(4), (1..<3).contains(2), (0..<4).contains { $0 == 3 })
