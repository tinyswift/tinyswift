// Patterns of values in `Any`, and `switch` as a value over them.
enum Color { case red, green(Int) }
enum Bad: Error { case a, b(String) }
func f(_ x: Any) -> String {
    switch x {
    case Color.red: return "red"
    case Color.green(let n) where n > 2: return "green \(n)"
    case Bad.b(let s): return s
    default: return "?"
    }
}
print(f(Color.red), f(Color.green(3)), f(Color.green(1)), f(Bad.b("x")), f(Optional<Int>.none as Any), f(2))
func a(_ x: Any) -> String { switch x { case is Int: "int"; default: "other" } }
func b(_ x: Any) -> String { switch x { case is Int: "int"; case let xs as [Any]: "[" + xs.map(b).joined(separator: ",") + "]"; default: "other" } }
print(a(1), b([1]))
func third(_ x: Any) -> String { switch x { case is Int: "int"; case let e as any Error: "error \(e)"; default: "other \(type(of: x))" } }
func fourth(_ x: Any) -> String { switch x { case let f as (Int) -> Int: "f\(f(1))"; default: "other" } }
func fifth(_ x: Any) -> String { switch x { case let (a, b) as (Int, String): "pair \(a)\(b)"; default: "other" } }
func inc(_ x: Int) -> Int { x + 1 }
print(third(1), third(Bad.a), third("x"), fourth(1), fourth(inc), fifth((1, "x")))
let kind = switch [1] as Any { case let xs as [Any]: "\(xs.count) values"; default: "one" }
print(kind)
