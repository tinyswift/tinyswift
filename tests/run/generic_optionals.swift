// A generic function's `T` from a value and an optional is the optional.
func eq<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
func pick<T>(_ a: T, _ b: T) -> T { a }
func all<T>(_ xs: T...) -> [T] { xs }
struct Box<T> { let a: T; let b: T; init(_ a: T, _ b: T) { self.a = a; self.b = b } }
let d = ["a": 1], names: [String?] = ["x", nil]
print(eq(1, d["a"]), eq(d["b"], 2), eq(d["b"], nil), eq("x", names[0]), eq([1], Optional([1])))
print(pick(1, d["a"]) as Any, all(1, d["b"], 3).count, Box(1, d["a"]).b as Any, Box(d["b"], 7).b as Any)
let r = pick(5, d["a"]); if let r { print(r + 1) }
