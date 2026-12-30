// `let x: T = .start.next()`: chains that start with a member of the type
// that they give.
struct Color: Equatable {
    var r = 0, g = 0
    static let red = Color(r: 9), black = Color()
    static func gray(_ v: Int) -> Color { Color(r: v, g: v) }
    static var maybe: Color? { Color(r: 1) }
    static func maker(_ g: Int) -> (Int) -> Color { { r in Color(r: r, g: g) } }
    static let parts = (Color.red, 5)
    var darker: Color { Color(r: r / 2, g: g / 2) }
    func with(g: Int) -> Color { Color(r: r, g: g) }
    func half() -> Color? { r > 1 ? darker : nil }
    subscript(_ n: Int) -> Color { Color(r: r * n, g: g * n) }
}
enum Level: Int {
    case low, high
    var next: Level { self == .low ? .high : .low }
    func moved(_ by: Int) -> Level { by % 2 == 0 ? self : next }
}
class Node {
    let name: String
    init(_ name: String) { self.name = name }
    static let root = Node("root")
    func child(_ n: String) -> Node { Node(name + "/" + n) }
}
struct Box<T> {
    var v: T
    static func of(_ v: T) -> Box<T> { Box(v: v) }
    func twice(_ f: (T) -> T) -> Box<T> { Box(v: f(f(v))) }
}
func show(_ c: Color) { print(c.r, c.g) }
func give() -> Color { .red.with(g: 3) }
let a: Color = .red.darker
let b: Color = .gray(8).darker.with(g: 1)
let c: Color? = .red.half()?.half()
let d: Color = .maybe!.with(g: 7)
let e: Color = .maker(2)(6)
let f: Color = .red[2].darker
let g: Color = .parts.0
let h: Color = .init(r: 4).darker
let i: Color? = .black.half()?.darker
show(a); show(b); show(c!); show(d); show(e); show(f); show(g); show(h); print(i == nil)
show(.gray(6).darker)
show(give())
print(a == .red.darker, a != .red.darker, [Color.red, .red.darker, .gray(2)[3]].map { $0.r })
let l: Level = .low.next
print(l, Level.high == .low.next, l == .high.moved(3))
func rank(_ l: Level = .low.next.next) -> Int { l.rawValue }
print(rank(), rank(.high.moved(2)))
let n: Node = .root.child("a").child("b")
print(n.name)
let x: Box<Int> = .of(3).twice { $0 * 2 }
print(x.v)
let m: Int = .max.byteSwapped.byteSwapped
print(m == .max)
var k = Color.black
k = l == .high ? .red.darker : .black.darker
show(k)
