// Structs, tuples, enums and optionals made only of numbers and Bools:
// the value types tinyIR takes apart into scalar leaves.

struct Point: Equatable {
    var x: Int
    var y: Int

    var lengthSquared: Int { x * x + y * y }

    func offset(by d: Point) -> Point {
        Point(x: x + d.x, y: y + d.y)
    }

    mutating func scale(_ k: Int) {
        x *= k
        y *= k
    }
}

struct Rect {
    var origin = Point(x: 0, y: 0)
    var size: Point
    var filled = false

    init(width: Int, height: Int) {
        size = Point(x: width, y: height)
    }

    var area: Int {
        get { size.x * size.y }
        set { size.y = newValue / size.x }
    }
}

enum Direction {
    case north, east, south, west

    var turnedRight: Direction {
        switch self {
        case .north: return .east
        case .east: return .south
        case .south: return .west
        case .west: return .north
        }
    }

    mutating func turnLeft() {
        self = turnedRight.turnedRight.turnedRight
    }
}

enum Shape {
    case circle(radius: Double)
    case rect(w: Double, h: Double)
    case dot

    func area() -> Double {
        switch self {
        case .circle(let r): return 3.0 * r * r
        case let .rect(w, h): return w * h
        case .dot: return 0.0
        }
    }
}

enum Level: Int {
    case low = 1, mid = 5, high = 10
}

func swapPoints(_ a: inout Point, _ b: inout Point) {
    let t = a
    a = b
    b = t
}

func swapInts(_ a: inout Int, _ b: inout Int) {
    (a, b) = (b, a)
}

func divmod(_ a: Int, _ b: Int) -> (q: Int, r: Int) {
    (a / b, a % b)
}

func firstEven(_ a: Int, _ b: Int, _ c: Int) -> Int? {
    if a % 2 == 0 { return a }
    if b % 2 == 0 { return b }
    if c % 2 == 0 { return c }
    return nil
}

func classify(_ n: Int) -> Int {
    switch n {
    case 0: return 0
    case 1...9: return 1
    case 10..<100: return 2
    case let m where m < 0: return -1
    default: return 3
    }
}

func countdown(_ n: Int) -> Int {
    var total = 0
    defer { print("countdown done") }
    for i in 0..<n {
        defer { total += 1 }
        if i == 3 { break }
    }
    return total
}

struct Walker {
    var pos = Point(x: 0, y: 0)
    var facing = Direction.north
    var steps = 0

    mutating func step() {
        switch facing {
        case .north: pos.y += 1
        case .east: pos.x += 1
        case .south: pos.y -= 1
        case .west: pos.x -= 1
        }
        steps += 1
    }
}

func nextCollatz(_ n: Int) -> Int? {
    if n == 1 { return nil }
    return n % 2 == 0 ? n / 2 : 3 * n + 1
}

func run() {
    var w = Walker()
    while w.steps < 10 {
        w.step()
        if w.steps % 3 == 0 { w.facing = w.facing.turnedRight }
        if w.pos.x > 2 { break }
    }
    print(w.pos, w.facing, w.steps)
    var n: Int? = 6
    var chain = 0
    while let k = n {
        chain += k
        n = nextCollatz(k)
    }
    print(chain)

    var p = Point(x: 3, y: 4)
    print(p, p.lengthSquared)
    p.scale(2)
    print(p)
    let q = p.offset(by: Point(x: 1, y: -1))
    print(q, q == Point(x: 7, y: 7), q != p)

    var a = Point(x: 1, y: 1)
    var b = Point(x: 2, y: 2)
    swapPoints(&a, &b)
    print(a, b)
    swapInts(&a.x, &b.y)
    print(a, b)

    var r = Rect(width: 4, height: 5)
    print(r.area, r.filled)
    r.area = 40
    r.origin.x += 7
    print(r.size, r.origin)

    let t = divmod(17, 5)
    print(t, t.q, t.r)
    var (u, v) = (1, 2)
    (u, v) = (v, u)
    print(u, v)
    var nested = ((1, 2.5), true)
    nested.0.1 = 3.5
    print(nested)

    var d = Direction.north
    print(d, d.turnedRight)
    d.turnLeft()
    print(d)
    print(d == .west, d == Direction.east)

    let shapes = (Shape.circle(radius: 2.0), Shape.rect(w: 2.0, h: 3.5), Shape.dot)
    print(shapes.0.area(), shapes.1.area(), shapes.2.area())
    print(shapes.1)
    switch shapes.1 {
    case .rect(let w, _) where w > 1.0: print("width", w)
    default: print("other")
    }

    print(Level.mid.rawValue, Level(rawValue: 10) == .high, Level(rawValue: 3) == nil)

    let e = firstEven(3, 8, 5)
    let none = firstEven(1, 3, 5)
    print(e, none)
    print(e ?? -1, none ?? -1)
    if let x = e, x > 4 {
        print("even", x)
    }
    guard let y = e else { return }
    print(y + 1)
    print(e! * 2)
    var maybe: Point? = nil
    print(maybe?.x, maybe == nil)
    maybe = Point(x: 9, y: 8)
    print(maybe?.lengthSquared, maybe)
    let wrapped: (Int?, Direction?) = (nil, .south)
    print(wrapped)

    print(classify(0), classify(7), classify(42), classify(-3), classify(500))
    print(countdown(10), countdown(2))
}

run()
