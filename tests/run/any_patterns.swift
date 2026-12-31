// Patterns that ask for an `any P`, in `switch`, `catch` and conditions.
protocol Shape { var area: Double { get } }
protocol Named { var name: String { get } }
struct Square: Shape, Named { var side: Double; var area: Double { side * side }; var name: String { "square" } }
struct Dot: Named { var name = "dot" }
protocol Coded: Error { var code: Int { get } }
struct Lost: Coded { var code = 404 }
struct Other: Error {}

func tell(_ x: Any) -> String {
    switch x {
    case let n as Int: return "number \(n)"
    case let s as any Shape where s.area > 10: return "large \(s.area)"
    case var s as any Shape & Named where s.area > (s.name.isEmpty ? 1 : 2):
        s = Square(side: 1)
        return "medium, now \(s.area)"
    case is any Shape: return "small"
    case let n as any Named:
        let name = n.name
        return name
    case let f as (Int) -> Int: return "function \(f(2))"
    default: return "other"
    }
}
for x in [1, Square(side: 4), Square(side: 2), Square(side: 1), Dot(), { (n: Int) -> Int in n * 3 }, "text"] as [Any] {
    print(tell(x))
}
func generic<T>(_ x: T) -> String {
    switch x {
    case let i as Int: return "Int \(i)"
    case let n as any Named: return n.name
    case _: return "none"
    }
}
print(generic(3), generic(Dot()), generic(2.5))
for e in [Lost(), Lost(code: 500), Other()] as [any Error] {
    do {
        throw e
    } catch let c as any Coded where c.code < 500 {
        print("coded", c.code)
    } catch is any Coded {
        print("server")
    } catch {
        print("unknown", error)
    }
}
let values: [Any] = [Dot(), 5, Square(side: 3)]
for v in values {
    if case let n as any Named = v { print(n.name, terminator: " ") }
    if case is any Shape = v { print("shape", terminator: " ") }
}
print()
