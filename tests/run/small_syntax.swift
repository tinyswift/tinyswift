// Small pieces of syntax: ownership markers, labels in function types,
// generic type aliases, aliases for several protocols, `class func`, `()`.
typealias Pair<T> = (T, T)
typealias Table<Key: Hashable, Value> = [Key: [Value]]
typealias Maker<T> = (_ count: Int) -> [T]

func swapped<T>(_ p: Pair<T>) -> Pair<T> { (p.1, p.0) }
print(swapped((1, 2)), swapped(("a", "b")))

var table: Table<String, Int> = [:]
table["a"] = [1, 2]
print(table["a"]!.count)

func build(_ make: Maker<String>) -> Int { make(3).count }
print(build { n in Array(repeating: "x", count: n) })

struct Box<T> {
    var value: T
}
typealias Boxes<T> = [Box<T>]
typealias IntBox = Box<Int>
typealias Twice<T> = Box<Box<T>>
let boxes: Boxes<Int> = [Box(value: 4), IntBox(value: 5)]
print(boxes[0].value + boxes[1].value)
print(Twice<Int>(value: Box(value: 6)).value.value)

enum Outer {
    struct Inner<T> {
        var it: T
    }
}
let inner: Outer.Inner<Int>? = Outer.Inner<Int>(it: 7)
print(inner!.it)

protocol Named { var name: String { get } }
protocol Aged { var age: Int { get } }
typealias Person = Named & Aged
struct Pupil: Person {
    let name: String
    let age: Int
}
struct Teacher: Named & Aged {
    let name = "T"
    let age = 40
}
func describe<P: Person>(_ p: P) -> String { "\(p.name) \(p.age)" }
func older(_ a: any Person, _ b: Named & Aged) -> String { a.age > b.age ? a.name : b.name }
func some(_ p: some Person) -> Int { p.age }
extension Named where Self: Person {
    var both: String { "\(name)\(age)" }
}
print(describe(Pupil(name: "P", age: 9)), older(Pupil(name: "P", age: 9), Teacher()), some(Teacher()), Teacher().both)

class Shape {
    class func sides() -> Int { 0 }
    class var title: String { "shape" }
}
print(Shape.sides(), Shape.title)

func take(_ x: __owned [Int], _ y: __shared String) -> Int { x.count + y.count }
print(take([1, 2], "abc"))
let combine: (_ a: Int, _: Int) -> Int = { $0 * 10 + $1 }
print(combine(1, 2))

func nothing() -> () { return () }
let run: () -> () = { () }
nothing()
run()
_ = ()
()
print("done")

enum Event {
    case named(_ name: String)
    case at(x: Int, _ y: Int)
}
if case .named(let n) = Event.named("e"), case .at(let x, let y) = Event.at(x: 1, 2) {
    print(n, x, y)
}

// Types called through their aliases.
typealias Id = Int
typealias Text = String
typealias Ev = Event
print(Id("12") ?? 0, Id.max > 5, Text(77), IntBox(value: 8).value)
switch Ev.at(x: 3, 4) {
case Ev.at(let x, let y): print(x + y)
case Ev.named: print("named")
}
