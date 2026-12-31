// `case 1?:`, and values as the patterns of optional values.
let a: Int? = 1; let s: String? = "go"
switch a { case 1?: print("one"); case .none: print("n"); default: print("d") }
switch (s, a) { case ("go"?, let d?): print(d); default: print("x") }
if case ("go"?, _) = (s, a) { print("yes") }
switch s { case "a"?, "go"?: print("in"); case _?: print("some"); case nil: print("nil") }
enum E { case p, q(Int?) }
let e: E? = .q(3)
switch e { case .p?: print("p"); case .q(3?)?: print("q3"); case .q?: print("q"); case nil: print("nil") }
let oo: String? = "a"
switch oo { case "a": print("A"); case nil: print("nil"); default: print("other") }
let n: Int? = 3
switch n { case 1: print("1"); case 3: print("3"); default: print("d") }
switch (oo, n) { case ("a", 3): print("both"); default: print("none") }
switch (oo, 5) { case ("b", _): print("b"); case ("a", let k): print(k); default: print("none") }
enum F { case x(String?), y }
if case .x("q") = F.x("q") { print("x q") }
let ch = "hello".first
switch ch { case "h": print("h"); case nil: print("empty"); default: print("?") }
let w = "b"
if case w = Optional("b") { print("w") }
switch Optional(2.5) { case -1: print("neg"); case 2.5: print("2.5"); default: break }
func word(_ parts: [String]) -> String { switch (parts.first, parts.dropFirst().first) { case ("take", .some(let t)): return "take \(t)"; case ("look", nil): return "look"; case ("quit", _): return "quit"; default: return "?" } }
print(word(["take", "x"]), word(["look"]), word(["quit", "z"]), word(["take"]), word([]))
let big: UInt8? = 200
switch big { case 200: print("200"); case .none: print("none"); case .some: print("some") }
