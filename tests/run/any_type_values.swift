// Types as values of any type.
struct Y {}
let ts: [Any.Type] = [Int.self, [String?].self, (Int, Bool).self]
print(ts)
let t: Any.Type = [Int].self
print(t)
