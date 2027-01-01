// Values of the type `View.Type`, for a class with subclasses.
class View {
    class var kind: String { "view" }
    static let count = 3
    class func make(_ n: Int) -> View { View(n) }
    let n: Int
    required init(_ n: Int) { self.n = n }
    func draw() -> String { "view \(n)" }
}
class Button: View {
    override class var kind: String { "button" }
    override class func make(_ n: Int) -> View { Button(n * 10) }
    override func draw() -> String { "button \(n)" }
}
final class Toggle: Button { override class var kind: String { "toggle" }; override func draw() -> String { "toggle/" + super.draw() } }
let types: [View.Type] = [View.self, Button.self, Toggle.self]
for t in types { print(t, t.kind, t.count, t.make(2).draw(), t.init(7).draw()) }
var current: View.Type = Button.self
print(current == Button.self, current == View.self, current.kind)
current = Toggle.self
func build(_ t: View.Type, _ ns: Int...) -> [View] { ns.map { t.init($0) } }
print(build(current, 1, 2).map { $0.draw() }, build(View.self, 3).map { $0.draw() })
let some: View = Toggle(1)
let dynamic = type(of: some)
print(dynamic, dynamic.kind, dynamic.init(4).draw(), dynamic == Toggle.self)
struct Registry {
    private var known: [String: View.Type] = [:]
    mutating func add(_ t: View.Type) { known[t.kind] = t }
    func make(_ kind: String, _ n: Int) -> View? { known[kind].map { $0.init(n) } }
}
var registry = Registry()
types.forEach { registry.add($0) }
print(registry.make("button", 5)?.draw() ?? "none", registry.make("menu", 1)?.draw() ?? "none")
let any: Any.Type = Button.self
if let v = any as? View.Type { print("a view:", v.kind) }
print(any is Toggle.Type, Int.self is View.Type)
extension View { var copy: View { type(of: self).init(n + 1) } }
print(some.copy.draw(), types.map { $0.kind }.joined(separator: "+"))
class Shape { required init() {}; class func name() -> String { "\(self)" }; func area() -> Double { 0 } }
class Square: Shape { override func area() -> Double { 4 } }
func all(_ ts: [Shape.Type]) -> Double { ts.reduce(0) { $0 + $1.init().area() } }
print(all([Shape.self, Square.self]), Square.name())
