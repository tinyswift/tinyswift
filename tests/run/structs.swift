struct Point {
    var x: Double
    var y: Double

    func length() -> Double {
        return (x * x + y * y)
    }

    func adding(_ other: Point) -> Point {
        return Point(x: x + other.x, y: self.y + other.y)
    }

    mutating func scale(by k: Double) {
        x *= k
        self.y = y * k
    }

    mutating func reset() {
        self = Point(x: 0, y: 0)
    }
}

struct Counter {
    let name: String
    var count = 0
    let step = 1

    mutating func tick() {
        count += step
    }

    mutating func tickTwice() {
        tick()
        tick()
    }

    func describe() {
        print("\(name): \(count)")
    }
}

struct Rect {
    var origin: Point
    var size: Point

    func area() -> Double {
        return size.x * size.y
    }
}

var p = Point(x: 3, y: 4)
print(p)
print(p.length())
p.scale(by: 2)
print(p.x, p.y)
let q = p.adding(Point(x: 1, y: 1))
print(q)
p.reset()
print(p)

var c = Counter(name: "clicks")
c.tick()
c.tickTwice()
c.describe()
print(c)
var c2 = Counter(name: "other", count: 10)
c2.count -= 3
print(c2.count)

// Value semantics: copies are independent.
var r = Rect(origin: Point(x: 0, y: 0), size: Point(x: 2, y: 3))
var r2 = r
r2.size.x = 10
r.origin.y += 1.5
print(r.area(), r2.area(), r.origin.y, r2.origin.y)
print(r)

func makeRect(w: Double) -> Rect {
    return Rect(origin: Point(x: 0, y: 0), size: Point(x: w, y: w))
}
print(makeRect(w: 4).area(), makeRect(w: 2).size.x)
