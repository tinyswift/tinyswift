// Modifiers, attributes and conditions that change little.
#if _runtime(_ObjC) || _endian(big)
let where_ = "elsewhere"
#elseif _pointerBitWidth(_64) || _pointerBitWidth(_32)
let where_ = "here"
#endif
print(where_)
protocol Shape {
    __consuming func area() -> Int
    @_borrowed var name: String { get }
}
struct Square: Shape {
    let side: Int
    var name: String { "square" }
    __consuming func area() -> Int { side * side }
    var scale: Int {
        _read { fatalError("no scale") }
        _modify { fatalError("no scale") }
    }
    var copy: Square {
        borrowing _read { yield self }
    }
}
class Page {
    dynamic func text() -> String { "page" }
    lazy var words = ["a", "b"]
    lazy var title: String = text() + "!"
}
final class Cover: Page { override dynamic func text() -> String { "cover" } }
print(Square(side: 3).area(), Square(side: 2).copy.name, Cover().title, Page().words)
struct File: ~Copyable {
    let id: Int
    consuming func close() { let me = consume self; print("closed", me.id) }
}
File(id: 4).close()
// Local variables that get their value when it is first needed.
func count(_ start: Int) -> [Int] {
    var made = 0
    lazy var total: Int = { made += 1; return start * 2 }()
    if start > 2 { return [made, total, total, made] }
    total = 7
    lazy var name = "n"
    name += "x"
    lazy var none: Int? = { made += 10; return nil }()
    return [made, total, name.count, none ?? 0, none ?? 1, made]
}
print(count(5), count(1))
enum Step { case run((Int) -> Int), stop }
func make() -> Step { .run { $0 + 1 } }
let step: Step = .run { $0 * 3 }
if case .run(let f) = step, case .run(let g) = make() { print(f(4), g(4)) }
let small: Float32 = 1.5, wide: Float64 = 2.25, n: CInt = 7
print(small, wide, n, CInt.max, CUnsignedChar(200))
