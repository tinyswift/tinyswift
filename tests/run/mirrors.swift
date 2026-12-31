// What the parts of any value are: `Mirror` and `dump`.
struct Point { var x = 1; let name: String; var tags = ["a", "b"]; }
class Animal { var legs = 4; init() {} }
class Dog: Animal { let name = "Rex"; lazy var late = 5; weak var friend: Dog? = nil; var other: Animal? = nil }
enum Shape { case dot, circle(Double), rect(w: Int, h: Int), pair(Int, String), named(at: Point) }
struct Temp: CustomStringConvertible { var c = 1.5; var description: String { "\(c)C" } }
struct Own: CustomReflectable { var customMirror: Mirror { Mirror(self, children: ["one": 1, "two": "2"], displayStyle: .struct) } }
func show(_ x: Any) {
    let m = Mirror(reflecting: x)
    print(m, m.displayStyle.map { "\($0)" } ?? "nil", m.children.count, m.superclassMirror?.children.count ?? -1)
    for (label, value) in m.children { print("  ", label ?? "-", value) }
}
let p = Point(name: "p")
let d = Dog(); d.other = d
show(p); show(d); show(d as Animal); show(Shape.dot); show(Shape.circle(2)); show(Shape.rect(w: 1, h: 2)); show(Shape.pair(1, "z"))
show(5); show("s"); show([1, 2]); show(["k": 1.5]); show((1, b: "t")); show(Optional(3) as Any); show(Temp()); show(Own()); show(1..<4); show(Set([7]))
print(Mirror(reflecting: p).descendant("tags", 1) ?? "-", Mirror(reflecting: p).descendant("no") == nil)
dump(p)
dump(d, name: "dog")
dump([Shape.dot, .circle(2), .rect(w: 1, h: 2)], maxItems: 5)
dump((1, b: "t")); dump(["k": [1, 2]]); dump(Optional(3)); dump(Temp()); dump("s"); dump(7, name: "n", indent: 2)
dump(p, maxDepth: 1)
var out = ""
let same = dump(Own(), to: &out)
print(out, type(of: same))
