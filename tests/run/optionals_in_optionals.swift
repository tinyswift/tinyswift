// `a??.b`: the parts of what an optional in an optional holds.
struct P { var n: Int; var xs: [Int]; func twice() -> Int { n * 2 } }
class C { let name: String; init(_ name: String) { self.name = name } }
let ps: [P?] = [P(n: 1, xs: [4, 5]), nil]
print(ps.first??.n ?? 0, ps.last??.n ?? -1, ps.first??.twice() ?? 0, ps.first??.xs.count ?? 0)
let d: [String: [Int]?] = ["a": [7, 8], "b": nil]
print(d["a"]??[1] ?? 0, d["b"]??.count ?? -1, d["c"]??.count ?? -2)
let cs: [C?] = [nil, C("last")]
print(cs.last??.name ?? "-", cs.first??.name ?? "none", cs.last??.name.count ?? 0)
var deep: P?? = P(n: 3, xs: [])
if let n = deep??.n { print(n) }
deep = .some(nil)
print(deep??.n == nil, deep == nil)
let x: Int? = 5
print(x ?? 0, (x ?? 1) + 1)
