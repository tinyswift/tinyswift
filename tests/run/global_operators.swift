// Operators declared outside the types whose protocols ask for them.
infix operator <>: AdditionPrecedence
infix operator <>=: AssignmentPrecedence
prefix operator ^^
protocol Joinable { static func <> (a: Self, b: Self) -> Self; static func <>= (a: inout Self, b: Self); static prefix func ^^ (a: Self) -> Int }
extension Joinable { static func <>= (a: inout Self, b: Self) { a = a <> b } }
struct Words: Joinable { var w: [String] }
func <> (a: Words, b: Words) -> Words { Words(w: a.w + b.w) }
prefix func ^^ (a: Words) -> Int { a.w.count }
extension Int: Joinable {}
func <> (a: Int, b: Int) -> Int { a * 10 + b }
prefix func ^^ (a: Int) -> Int { 1 }
struct Box<Item> { var items: [Item] }
extension Box: Joinable {}
func <> <T>(a: Box<T>, b: Box<T>) -> Box<T> { Box(items: a.items + b.items) }
prefix func ^^ <T>(a: Box<T>) -> Int { a.items.count }
func all<T: Joinable>(_ x: T, _ y: T) -> (T, Int) { var z = x <> y; z <>= y; return (z, ^^z) }
print(all(Words(w: ["a"]), Words(w: ["b"])).0.w)
print(all(1, 2), all(Box(items: ["p"]), Box(items: ["q"])).0.items, Words(w: ["x"]) <> Words(w: []))

struct G<T: Equatable>: Equatable { var x: T; var y = 0 }
func == <U>(a: G<U>, b: G<U>) -> Bool { a.x == b.x }
print(G(x: 1, y: 1) == G(x: 1, y: 2), G(x: 1) != G(x: 1, y: 2), [G(x: 1, y: 1)].contains(G(x: 1, y: 2)))
struct H<T, U> { var a: T; var b: U }
extension H: Equatable where T: Equatable, U: Equatable {}
func == <A: Equatable, B: Equatable>(x: H<A, B>, y: H<A, B>) -> Bool { x.a == y.a }
print(H(a: 1, b: "x") == H(a: 1, b: "y"), [H(a: 1, b: 2)].firstIndex(of: H(a: 1, b: 3)) ?? -1)
final class Node<T: Comparable>: Comparable { let v: T; init(_ v: T) { self.v = v } }
func == <T>(a: Node<T>, b: Node<T>) -> Bool { a.v == b.v }
func < <T>(a: Node<T>, b: Node<T>) -> Bool { a.v < b.v }
print([Node(3), Node(1), Node(2)].sorted().map { $0.v }, Node(1) < Node(2), Node("a") >= Node("b"))
enum Opt<W> { case none, some(W) }
func == <W: Equatable>(a: Opt<W>, b: Opt<W>) -> Bool { switch (a, b) { case (.none, .none): return true; case (.some(let x), .some(let y)): return x == y; default: return false } }
print(Opt.some(1) == .some(1), Opt<Int>.none == .some(2))
