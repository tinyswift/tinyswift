protocol Shape {
    var name: String { get }
    func area() -> Double
}

protocol Describable {
    func describe() -> String
}

extension Describable {
    func describe() -> String {
        return "something"
    }

    func shout() -> String {
        return describe() + "!"
    }
}

extension Shape {
    func summary() -> String {
        return "\(name) with area \(area())"
    }
}

struct Circle: Shape, Describable {
    var radius: Double
    var name: String { return "circle" }

    func area() -> Double {
        return 3.0 * radius * radius
    }
}

struct Square {
    var side: Double
    let name = "square"
}

extension Square: Shape {
    func area() -> Double {
        return side * side
    }
}

extension Square: Describable {
    func describe() -> String {
        return "a square of side \(side)"
    }
}

protocol Counter {
    var count: Int { get set }
    mutating func increment()
}

extension Counter {
    mutating func increment() {
        count += 1
    }

    mutating func add(_ n: Int) {
        for _ in 0..<n {
            increment()
        }
    }
}

struct Clicks: Counter {
    var count = 0
}

protocol Named {
    var name: String { get }
}

protocol Greeter: Named {
    func greet() -> String
}

extension Greeter {
    func greet() -> String {
        return "Hello from \(name)"
    }
}

final class Robot: Greeter {
    let name: String

    init(name: String) {
        self.name = name
    }
}

func totalArea<S: Shape>(_ shapes: [S]) -> Double {
    var total = 0.0
    for s in shapes {
        total += s.area()
    }
    return total
}

func loudest<T>(_ x: T) -> String where T: Describable {
    return x.shout()
}

struct Box<T: Shape>: Describable {
    var item: T

    func describe() -> String {
        return "box of \(item.name)"
    }
}

extension Box {
    func doubled() -> Double {
        return item.area() * 2
    }
}

struct Point {
    var x: Int
    var y: Int
}

extension Point {
    init(both v: Int) {
        self.init(x: v, y: v)
    }

    var sum: Int {
        return x + y
    }

    static func origin() -> Point {
        return Point(x: 0, y: 0)
    }
}

let c = Circle(radius: 1.0)
let sq = Square(side: 2.0)
print(c.summary())
print(sq.summary())
print(c.describe(), "|", sq.describe())
print(c.shout(), sq.shout())
print(totalArea([c, Circle(radius: 2.0)]), totalArea([sq]))
print(loudest(sq))
var clicks = Clicks()
clicks.increment()
clicks.add(3)
print(clicks.count)
let r = Robot(name: "R2")
print(r.greet())
let b = Box(item: sq)
print(b.describe(), b.doubled(), loudest(b))
let p = Point(both: 4)
print(p.sum, Point(x: 1, y: 2).sum, Point.origin())
