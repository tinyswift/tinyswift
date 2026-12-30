// Types of protocols as values: what an `any P.Type` holds is known when the
// program runs.
protocol Shape {
    init(size: Int)
    static var kind: String { get }
    static func unit() -> Self
    var area: Int { get }
}
extension Shape {
    static func pair() -> [Int] { return [unit().area, 2] }
}
struct Square: Shape {
    var size: Int
    static var kind: String { return "square" }
    static func unit() -> Square { return Square(size: 1) }
    var area: Int { return size * size }
}
final class Line: Shape {
    let size: Int
    required init(size: Int) { self.size = size }
    static let kind = "line"
    static func unit() -> Line { return Line(size: 1) }
    var area: Int { return 0 }
}
let all: [any Shape.Type] = [Square.self, Line.self]
for t in all {
    print(t.kind, t.init(size: 3).area, t.unit().area, t.pair(), t)
}
let s: any Shape = Square(size: 2)
print(type(of: s), type(of: s).kind)
let a: Any = 5
print(type(of: a), type(of: a) == Int.self, type(of: s) == Square.self, all[0] == all[1], all[0] != all[1])
if let p = type(of: s as Any) as? any Shape.Type { print("shape", p.kind) }
if let p = type(of: a) as? Shape.Type { print("shape", p.kind) } else { print("no shape") }
print(type(of: a) is Int.Type, all[1] is Line.Type)
enum E: Error { case x }
do { throw E.x } catch { print(type(of: error), error) }
func name(of t: Any.Type) -> String { return "\(t)" }
print(name(of: Square.self), name(of: all[1]), String(describing: type(of: a)))
