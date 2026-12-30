// `some P` for variables and properties, also as an associated type.
protocol Shape { func name() -> String }
struct Square: Shape { func name() -> String { return "square" } }
struct Circle: Shape { func name() -> String { return "circle" } }
let first: some Shape = Square()
var second: some Shape { Circle() }
struct Pair {
    let left: some Shape = Square()
    static let shared: some Shape = Circle()
    var right: some Shape { Circle() }
}
print(first.name(), second.name(), Pair().left.name(), Pair().right.name(), Pair.shared.name())
@resultBuilder enum ViewBuilder {
    static func buildBlock<V: View>(_ v: V) -> V { return v }
    static func buildBlock<A: View, B: View>(_ a: A, _ b: B) -> Both<A, B> { return Both(a: a, b: b) }
}
protocol View {
    associatedtype Body: View
    @ViewBuilder var body: Body { get }
}
extension Never: View { var body: Never { fatalError() } }
struct Text: View {
    var text: String
    var body: Never { fatalError() }
}
struct Both<A: View, B: View>: View {
    var a: A
    var b: B
    var body: Never { fatalError() }
}
struct Title: View { var body: some View { Text(text: "title") } }
struct Page: View {
    var body: some View {
        Title()
        Text(text: "page")
    }
}
print(Page().body.a.body.text, Page().body.b)
print(type(of: Page().body))
func inner<V: View>(_ v: V) -> V.Body { return v.body }
print(inner(Title()))
protocol Maker {
    associatedtype Made: Equatable
    func make() -> Made
}
struct Threes: Maker { func make() -> some Equatable { return 3 } }
print(Threes().make() == Threes().make())
