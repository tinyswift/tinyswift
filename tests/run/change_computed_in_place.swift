// Computed properties and subscripts changed in place: the getter gives a
// copy, which goes to the setter afterwards.

struct Point {
    var x = 1

    mutating func up() -> Int {
        x += 1
        return x
    }
}

enum Broken: Error {
    case now
}

struct Shape {
    var raw = [1]
    var origin = Point()

    var items: [Int] {
        get { return raw }
        set {
            raw = newValue
            print("items =", newValue)
        }
    }

    var point: Point {
        get { return origin }
        set {
            origin = newValue
            print("point =", newValue.x)
        }
    }

    subscript(i: Int) -> Point {
        get { return Point(x: i) }
        set { print("[\(i)] =", newValue.x) }
    }

    static var count = 0
    static var names: [String] {
        get { return Array(repeating: "n", count: count) }
        set { count = newValue.count }
    }

    mutating func grow() -> Int {
        items.append(100)
        self.items[0] += 1
        return items.removeLast()
    }

    mutating func fail(_ yes: Bool) throws {
        try items.append(value(yes))
    }

    func value(_ yes: Bool) throws -> Int {
        if yes {
            throw Broken.now
        }
        return 5
    }
}

final class Holder {
    var shape = Shape()

    var copy: Shape {
        get {
            print("get copy")
            return shape
        }
        set {
            print("set copy")
            shape = newValue
        }
    }

    func add() {
        copy.items.append(7)
    }
}

var stored = [3]
var global: [Int] {
    get { return stored }
    set { stored = newValue }
}

func add(_ xs: inout [Int], _ x: Int) {
    xs.append(x)
}

func holder(_ h: Holder) -> Holder {
    print("holder")
    return h
}

func run(_ f: () -> Void) {
    f()
}

func local() {
    var s = Shape()
    let last = s.items.removeLast()
    let up: Int = s.point.up()
    print(last, up, s.grow())
    run { s.items.append(8) }
    print(s.raw)
}

var s = Shape()
s.items.append(2)
s.items += [3]
s.items[0] = 7
s.items[0] += 1
s.point.x = 5
s.point.x += 1
print(s.point.up())
add(&s.items, 9)
s.items.sort()
let popped = s.items.popLast()
print(popped ?? 0, s.raw, s.origin.x)
print(s[3].up())
s[4].x += 1
Shape.names.append("x")
Shape.names += ["y", "z"]
print(Shape.count)
global.append(4)
global[0] = 1
add(&global, 5)
print(stored)
let h = Holder()
h.add()
h.copy.point.x = 4
holder(h).copy.items.append(6)
print(h.shape.raw, h.shape.origin.x)
let maybe: Holder? = h
maybe?.copy.items.append(3)
print(h.shape.raw)
do {
    try s.fail(false)
    try s.fail(true)
} catch {
    print("failed", s.raw)
}
local()
