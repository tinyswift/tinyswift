// Programs that use what Lib.swift does not let them, each after a line
// with (the start of) the error. Swift must reject them too.
// ---
// error: 'hidden' is inaccessible due to 'internal' protection level
print(Counter.zero.hidden)
// ---
// error: 'hidden' is inaccessible due to 'internal' protection level
var c = Counter(label: "c")
c.hidden = 3
// ---
// error: 'reset' is inaccessible due to 'internal' protection level
var c = Counter(label: "c")
c.reset()
// ---
// error: 'half' is inaccessible due to 'internal' protection level
print(Counter.zero.half)
// ---
// error: 'isFull' is inaccessible due to 'internal' protection level
print(Counter.zero.isFull)
// ---
// error: 'notFromIt' is inaccessible due to 'internal' protection level
print(Counter.zero.notFromIt())
// ---
// error: 'internalZero' is inaccessible due to 'internal' protection level
print(Counter.internalZero.label)
// ---
// error: 'Counter' initializer is inaccessible due to 'internal' protection level
print(Counter(count: 3).count)
// ---
// error: 'Point' initializer is inaccessible due to 'internal' protection level
print(Point(x: 1, y: 2).x)
// ---
// error: 'Empty' initializer is inaccessible due to 'internal' protection level
print(Counter.Empty().size)
// ---
// error: 'Plain' initializer is inaccessible due to 'internal' protection level
print(Plain().n)
// ---
// error: 'subscript' is inaccessible due to 'internal' protection level
var c = Counter(label: "c")
c.add()
print(c[back: 0])
// ---
// error: 'Trick' is inaccessible due to 'internal' protection level
let t: Counter.Trick = .jump
// ---
// error: 'Trick' is inaccessible due to 'internal' protection level
print(Counter.Trick.jump)
// ---
// error: 'Trick' is inaccessible due to 'internal' protection level
extension Counter {
    func f(_ t: Trick) {}
}
// ---
// error: 'secret' is inaccessible due to 'internal' protection level
struct Mine: Named {
    var name = "mine"
    func greet(_ who: String) -> String {
        return who
    }
}
print(Mine().secret())
// ---
// error: 'second' is inaccessible due to 'internal' protection level
print(Pair(1, 2).second)
// ---
// error: 'inner' is inaccessible due to 'internal' protection level
print(Pair(1, 2).inner())
// ---
// error: 'hidden' is inaccessible due to 'internal' protection level
extension Counter {
    func peek() -> Int {
        return hidden
    }
}
// ---
// error: 'area' is inaccessible due to 'internal' protection level
class Square: Shape {
    func grow() {
        area += 1
    }
}
// ---
// error: 'internalOnly' is inaccessible due to 'internal' protection level
print(Shape(sides: 1).internalOnly())
// ---
// error: 'cents' is inaccessible due to 'internal' protection level
let all = [Money(cents: 1), Money(cents: 2)].map { $0.cents }
// ---
// error: cannot assign to property: 'count' setter is inaccessible
var c = Counter(label: "c")
c.count = 3
// ---
// error: cannot assign to property: 'count' setter is inaccessible
extension Counter {
    mutating func cheat() {
        count = 3
    }
}
// ---
// error: cannot use mutating member on immutable value: 'steps' setter is inaccessible
var c = Counter(label: "c")
c.steps.append(3)
// ---
// error: cannot pass immutable value as inout argument: 'count' setter is inaccessible
func bump(_ n: inout Int) {
    n += 1
}
var c = Counter(label: "c")
bump(&c.count)
// ---
// error: cannot assign to property: 'double' setter is inaccessible
var c = Counter(label: "c")
c.double = 4
// ---
// error: cannot assign to property: 'made' setter is inaccessible
Counter.made = 3
// ---
// error: cannot assign to value: 'total' setter is inaccessible
total = 3
// ---
// error: cannot inherit from non-open class 'Closed' outside of its defining module
class Mine: Closed {}
// ---
// error: overriding non-open instance method outside of its defining module
class Mine: Shape {
    override func fixed() -> String {
        return "mine"
    }
}
// ---
// error: method does not override any method from its superclass
class Mine: Shape {
    override func internalOnly() -> String {
        return "mine"
    }
}
// ---
// error: 'Mine' cannot be constructed because it has no accessible initializers
class Mine: Sealed {}
print(Mine())
