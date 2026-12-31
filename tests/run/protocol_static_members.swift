// Static members of a protocol's extensions, for a generic parameter.
protocol Style { func text() -> String }
struct Plain: Style { func text() -> String { "plain" } }
struct Loud: Style {
    var level: Int
    func text() -> String { "loud \(level)" }
    var louder: Loud { Loud(level: level + 1) }
    func by(_ n: Int) -> Loud { Loud(level: level + n) }
}
struct Framed<T>: Style {
    var content: T
    func text() -> String { "[\(content)]" }
    func twice() -> Framed<T> { self }
}
struct Pair<A: Style, B: Style>: Style {
    var a: A
    var b: B
    func text() -> String { a.text() + " + " + b.text() }
}
extension Style where Self == Plain {
    static var plain: Plain { Plain() }
    static func made() -> Plain { Plain() }
}
extension Style where Self == Loud {
    static var loud: Self { Self(level: 1) }
    static func loud(_ level: Int) -> Loud { Loud(level: level) }
    static var maybe: Loud? { Loud(level: 9) }
}
extension Style where Self == Framed<Int> {
    static var seven: Framed<Int> { .init(content: 7) }
}
extension Style {
    static func framed<T>(_ content: T) -> Framed<T> where Self == Framed<T> { Framed(content: content) }
    static func pair<A: Style, B: Style>(_ a: A, _ b: B) -> Self where Self == Pair<A, B> { Self(a: a, b: b) }
}

func show<S: Style>(_ s: S) { print(s.text()) }
func some(_ s: some Style, times n: Int = 1) { print(s.text(), n) }
show(.plain)
show(.made())
show(.loud)
show(.loud(5))
show(.loud.louder)
show(.loud(2).by(3).louder)
show(.maybe!)
show(.seven)
show(.framed("a"))
show(.framed(1.5).twice())
some(.pair(.plain, .framed(true)), times: 2)
some(.loud)

struct Holder<S: Style> {
    var style: S
    init(style: S) { self.style = style }
    func with<T: Style>(style t: T) -> Holder<T> { Holder<T>(style: t) }
}
print(Holder(style: .loud).style.text())
print(Holder(style: .plain).with(style: .framed(3)).style.text())
let plain: Plain = .plain
let framed: Framed<String> = .framed("typed")
print(plain.text(), framed.text())
let any: any Style = .loud
let others: [any Style] = [.plain, .loud(3), .framed(2)]
print(any.text(), others.map { $0.text() })
