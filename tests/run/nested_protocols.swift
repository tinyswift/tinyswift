class Table {
    protocol Delegate: AnyObject {
        func selected(_ row: Int, in table: Table)
    }
    private protocol Source {
        var count: Int { get }
    }
    struct Fixed: Source {
        let count: Int
    }
    var delegate: Delegate?
    weak var other: (any Delegate)?
    private var source: any Source = Fixed(count: 3)
    func select(_ row: Int) {
        guard row < source.count else { return print("no row", row) }
        delegate?.selected(row, in: self)
        other?.selected(row, in: self)
    }
}
enum Shapes {
    enum Deep {
        protocol Shape {
            associatedtype Unit: Numeric
            var size: Unit { get }
        }
    }
    struct Box: Deep.Shape {
        var size = 2.5
    }
    static func sum<S: Deep.Shape>(_ a: S, _ b: S) -> S.Unit { a.size + b.size }
}
extension Shapes.Deep.Shape {
    func twice() -> Unit { size + size }
}
extension Shapes {
    protocol Named { var name: String { get } }
}
struct Line: Shapes.Deep.Shape, Shapes.Named, Equatable {
    let size: Int
    let name = "line"
}
final class Screen: Table.Delegate {
    let title: String
    init(_ title: String) { self.title = title }
    func selected(_ row: Int, in table: Table) { print(title, row, table.delegate === self) }
}
let table = Table()
let screen = Screen("main"), side = Screen("side")
table.delegate = screen
table.other = side
table.select(1)
table.select(4)
print(Shapes.sum(Line(size: 2), Line(size: 5)), Shapes.Box().twice(), Shapes.sum(Shapes.Box(), .init(size: 1)))
let named: [any Shapes.Named] = [Line(size: 1)]
for n in named where n is Line { print(n.name, n is any Shapes.Deep.Shape) }
func show(_ x: some Shapes.Named) { print(x.name) }
show(Line(size: 9))
struct Generic<T: Shapes.Deep.Shape> where T.Unit == Int {
    let shape: T
    var area: Int { shape.size * shape.size }
}
print(Generic(shape: Line(size: 7)).area)
