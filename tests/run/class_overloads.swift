// Methods and subscripts of classes that differ in their types: which one
// a subclass overrides, and `super[k]`.
class Shape {
    var log: [String] = []
    func add(_ x: Int) -> Self { log.append("int \(x)"); return self }
    func add(_ x: String) -> Self { log.append("string \(x)"); return self }
    func add(_ x: Bool) -> String { return "bool \(x)" }
    class func make(_ x: Int) -> String { return "make int \(x)" }
    class func make(_ x: String) -> String { return "make string \(x)" }
    static func read() -> Int { return 1 }
    static func read() -> String { return "one" }
    subscript(_ i: Int) -> String {
        get { return "at \(i)" }
        set { log.append("set \(i) \(newValue)") }
    }
    subscript(_ k: String) -> String {
        get { return "for \(k)" }
        set { log.append("set \(k) \(newValue)") }
    }
}
class Circle: Shape {
    var radius = 2
    override func add(_ x: String) -> Self {
        _ = super.add(x)
        _ = super.add(x.count)
        log.append("circle")
        return self
    }
    func add(_ x: Double) -> Self { log.append("double \(x)"); return self }
    override class func make(_ x: String) -> String { return "circle " + super.make(x) + super.make(3) }
    override subscript(_ k: String) -> String {
        get { return "circle " + super[k] + super[7] }
        set { super[k] = newValue + "!" }
    }
}
final class Dot: Circle {
    override func add(_ x: Int) -> Self { log.append("dot \(x)"); return self }
    override func add(_ x: Double) -> Self { log.append("dot double \(x)"); return self }
    func add(_ x: [Int]) -> Int { return x.count }
}
protocol Adds {
    func add(_ x: Int) -> Self
    func add(_ x: Bool) -> String
}
extension Shape: Adds {}
func use<T: Adds>(_ t: T) -> String { _ = t.add(41); return t.add(false) }

let shapes: [Shape] = [Shape(), Circle(), Dot()]
for s in shapes {
    print(s.add(1).add("two").add(true))
    s[1] = "x"
    s["k"] = "y"
    print(s[1], s["k"], use(s))
    print(s.log)
}
let c = Circle()
print(c.add(1.5).add(1).add("a").radius, c.log)
let d = Dot()
print(d.add(2.5).add(1).add("a").add([1, 2]), d.log)
print(Shape.make(1), Shape.make("a"), Circle.make(1), Circle.make("a"), Dot.make("b"))
let n: Int = Circle.read()
let t: String = Circle.read()
print(n, t)
let f: (Int) -> Circle = c.add
print(f(9).log.count)

class Base {
    func value() -> Int { return 1 }
    func item(_ x: Base) -> String { return "base" }
}
class Derived: Base {
    func value() -> String { return "one" }
    func item(_ x: Derived) -> String { return "derived" }
    override func item(_ x: Base) -> String { return "derived base" }
}
let v = Derived()
let a: Int = v.value()
let b: String = v.value()
print(a, b, v.item(v), v.item(Base()), (v as Base).item(v))

protocol Asks { func f(_ x: Int) -> String
    func f(_ x: String) -> String
    func g() -> Int
    func g() -> String }
class Both: Asks { func f(_ x: Int) -> String { return "int" }
    func f(_ x: String) -> String { return "string" }
    func g() -> Int { return 3 }
    func g() -> String { return "three" } }
class Other: Both { override func g() -> String { return "drei" } }
func ask<T: Asks>(_ p: T) {
    let i: Int = p.g()
    let s: String = p.g()
    print(p.f(1), p.f("x"), i, s)
}
ask(Both())
ask(Other())
let all: [any Asks] = [Both(), Other()]
for p in all {
    let i: Int = p.g()
    let s: String = p.g()
    print(p.f(1), p.f("x"), i, s)
}
