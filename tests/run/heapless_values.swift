// flags: --no-alloc
// Values without a heap: they are numbers, wherever they are.
struct Point: Equatable { var x = 0; var y = 0.5 }
struct Line { var from = Point(); var to: Point? = nil; var tag: (Int8, String)? = (1, "t") }
struct Empty: Equatable {}
enum Token: Equatable {
    case end
    case number(Double)
    case word(String, at: Int)
    case pair(Point, Point?)
    case none(Empty)
}
enum Side: String { case left, right = "R" }
enum Small: Int { case a = 3, b }

func next(_ n: Int) -> Token {
    switch n % 5 {
    case 0: return .end
    case 1: return .number(Double(n) / 2)
    case 2: return .word("w", at: n)
    case 3: return .pair(Point(x: n), n > 5 ? Point(x: n, y: 1) : nil)
    default: return .none(Empty())
    }
}
extension Token: CustomStringConvertible {
    var description: String {
        switch self {
        case .end: return "end"
        case .number: return "number"
        default: return "other"
        }
    }
}
var line = Line()
line.from.x += 3
line.to = Point(x: 9)
line.to?.y = 7.25
line.to!.x *= 2
line.tag?.0 = -4
line.tag!.1 = "changed \"q\"\n"
print(line)
print(line.from == Point(x: 3), line.to == nil, line.to?.x ?? -1, Empty() == Empty())
for i in 0..<10 {
    let t = next(i)
    print(i, t, t == next(i + 5), t == .end)
    switch t {
    case .number(let d) where d > 1: print("big", d)
    case .number(let d): print("small", d)
    case .word(let w, let at): print(w, at)
    case .pair(let p, let q): if let r = q { print("two", p.x, r.y) } else { print("one") }
    case .end, .none: print("-")
    }
}
print(Side(rawValue: "R") == .right, Side(rawValue: "x") == nil, Side.left.rawValue)
print(Small(rawValue: 4)!.rawValue, Small(rawValue: 9) == nil, Small.a)
func swapped<T, U>(_ p: (T, U)) -> (U, T) { return (p.1, p.0) }
print(swapped((1, "one")), swapped((Point(), true)))
func bump(_ p: inout Point, by n: Int = 1) -> Int { p.x += n; return p.x }
print(bump(&line.from), line.from.x)
if var q = line.to { print(bump(&q, by: 5)); line.to = q }
let nested: Int?? = .some(nil)
print(nested == nil, nested! == nil)
let triple: (Int, (Bool, Float), UInt8?) = (1, (true, 2.5), 200)
print(triple, triple.1.1)
var pairs = ((1, 2), (3, 4))
pairs.0.1 += 10; pairs.1 = pairs.0
print(pairs)
