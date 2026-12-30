// How wrapped properties start: defaults, arguments, initializers; generic and class wrappers.
@propertyWrapper
struct Default {
    var wrappedValue: Int
    init() { wrappedValue = 42 }
    init(fallback: Int, scale: Int = 1) { wrappedValue = fallback * scale }
}
extension Default { init(twice: Int) { self.init(fallback: twice, scale: 2) } }
struct Config {
    @Default var a
    @Default(fallback: 3) var b: Int
    @Default(twice: 4) var c: Int
    @Default() var d: Int
    var plain = 1
}
var c = Config()
print(c.a, c.b, c.c, c.d, c.plain)
c.a = 1
print(c.a)
let c2 = Config(b: Default(fallback: 9), plain: 5)
print(c2.a, c2.b, c2.plain)
@propertyWrapper final class Ref<T> {
    var wrappedValue: T
    init(wrappedValue: T) { self.wrappedValue = wrappedValue }
}
struct Holder { @Ref var n: Int = 1; @Ref var s: [String] }
let h = Holder(s: ["a"])
let h2 = h
h.n = 7
h.s.append("b")
print(h2.n, h2.s)
@propertyWrapper struct Lower {
    private var text = ""
    var wrappedValue: String { get { text } set { text = newValue.lowercased() } }
    init(wrappedValue: String) { self.wrappedValue = wrappedValue }
}
protocol Named { var name: String { get set } }
struct User: Named, Equatable { @Lower var name: String; static func == (a: User, b: User) -> Bool { a.name == b.name } }
var u = User(name: "ANN")
func rename<T: Named>(_ x: inout T) { x.name += "BO" }
rename(&u)
print(u.name, u == User(name: "annbo"))
@propertyWrapper struct Logged<V> {
    private var v: V
    private var log: [String]
    let label: String
    init(wrappedValue: V, label: String = "v") { v = wrappedValue; log = []; self.label = label }
    var wrappedValue: V { get { v } set { log.append("\(label)=\(newValue)"); v = newValue } }
    var projectedValue: [String] { get { log } set { log = newValue } }
}
struct App {
    @Logged(label: "count") var count = 0
    @Logged var pair: (Int, String) = (1, "a")
    @Logged var maybe: Int?
    @Logged var f: (Int) -> Int = { $0 + 1 }
    init() { maybe = 3; maybe = nil }
}
var app = App()
app.count += 2
app.pair.1 = "b"
print(app.count, app.$count, app.pair, app.$pair, app.maybe ?? -1, app.$maybe, app.f(1))
app.$count = []
print(app.$count)
struct Pair<A, B> { @Logged var a: A; @Logged var b: [B] = [] }
var pr = Pair<Int, String>(a: 1)
pr.b = ["z"]
print(pr.a, pr.b, pr.$b)
func use() -> Int {
    @propertyWrapper struct Twice { var wrappedValue: Int; var projectedValue: Self { self } }
    @Twice var z = 4
    z += 1
    return z + $z.wrappedValue
}
print(use())
print(app.$count.isEmpty, "\(app.$count)")
