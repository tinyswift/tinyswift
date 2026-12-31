let a = (1, "x"), b = (1, "y"); print(a < b, a > b, a <= a, a >= b, (1, 2, 3) < (1, 2, 4), (1, 2) < (0, 9), (2.5, 1) > (2.0, 0))
struct Pair { var k: Int; var n: String }
print([Pair(k: 2, n: "b"), Pair(k: 1, n: "z"), Pair(k: 2, n: "a")].sorted { ($0.k, $0.n) < ($1.k, $1.n) }.map(\.n))
print([(3, "c"), (1, "d")].sorted(by: <).map { $0.1 }, [(x: 1, y: 2), (x: 0, y: 5)].max { ($0.x, $0.y) < ($1.x, $1.y) }!.y)
let ps = "b:1,a:2".split(separator: ",").map { p in (p.first!, p.dropFirst(2)) }.sorted { ($0.0, $0.1) < ($1.0, $1.1) }
print(ps.map { "\($0.0)\($0.1)" })
let xs = "b=1;a=2".split(separator: ";").map { $0.split(separator: "=") }.map { ($0[0], $0[1]) }
print(xs.sorted { $0 < $1 }.map { $0.0 }, xs.min { ($0.1, $0.0) < ($1.1, $1.0) }!.0)
