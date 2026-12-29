// `Self` in classes is the class of the object, also in what they inherit;
// `class func` and `class var` can be overridden.
class Animal {
    required init() {}
    class var kind: String { "animal" }
    class func make() -> Self { print("making", kind); return Self() }
    static func twice() -> [Animal] { [make(), self.make()] }
    class func plural(_ n: Int) -> String { "\(n) \(kind)s" }
    func describe() -> String { "a " + Self.kind + ", " + Self.plural(2) }
    func copy() -> Self { Self() }
    var other: Self { Self.make() }
    func same<T>(_ x: T) -> Self? { print(x); return Self() }
}
class Dog: Animal {
    override class var kind: String { "dog" }
    func bark() -> String { "woof " + describe() }
}
class Puppy: Dog {
    override class func plural(_ n: Int) -> String { super.plural(n) + "!" }
    override class var kind: String { "small " + super.kind }
    override func describe() -> String { "puppy" }
}
let d = Dog()
print(d.describe(), d.copy().bark(), d.other.bark())
let a: Animal = Puppy()
print(a.describe(), a.copy() is Puppy, a.other.describe())
print(Dog.twice().map { $0.describe() })
print(Dog.plural(3), Animal.plural(1))
print(d.same(4)!.bark())
class Counter<T> {
    let v: T
    required init(_ v: T) { self.v = v }
    func with(_ v: T) -> Self { Self(v) }
    class func name() -> String { "counter" }
    func show() -> String { "\(Self.name()) \(v)" }
}
class IntCounter: Counter<Int> {
    override class func name() -> String { "ints" }
    func next() -> IntCounter { with(v + 1) }
}
print(IntCounter(1).next().show(), Counter("x").with("y").show())
class A {
    required init() {}
    func copy() -> Self { Self() }
    func plain() -> A { Self() }
    func me() -> Self { self }
    func name() -> String { "A" + Self.tag() }
    class func tag() -> String { "a" }
}
class B: A {
    override func name() -> String { "B" + super.name() }
    override class func tag() -> String { "b" }
}
let b: B = B().me()
print(b.name(), b.copy().name(), b.plain().name())
let up: A = b
print(up.name(), up.copy().name(), up.plain().name(), up.me() is B)
struct P {
    var x: Int
    static let zero = P(x: 0)
    static func a() -> P { self.init(x: self.zero.x + 1) }
    static func t() -> P.Type { self }
    static func b() -> P { self.a() }
}
print(P.a().x, P.b().x, P.t().init(x: 4).x)
class Machine {
    enum State { case on, off }
    var state = State.off
    var all = [State.on]
    func start() { state = State.on }
}
let machine = Machine()
print(machine.state == .off, machine.all[0] == .on)
machine.start()
print(machine.state == .off)
