// flags: --no-alloc
// A heapless program: structs, enums, optionals, tuples, string literals
// and closures that capture nothing.

struct Vec2 {
    var x: Int
    var y: Int

    func dot(_ o: Vec2) -> Int {
        return x * o.x + y * o.y
    }

    mutating func scale(by k: Int) {
        x *= k
        y *= k
    }
}

enum Shape {
    case circle(radius: Int)
    case rect(w: Int, h: Int)

    var area: Int {
        switch self {
        case .circle(let r):
            return 3 * r * r
        case let .rect(w, h):
            return w * h
        }
    }
}

enum Level: Int {
    case low = 1, mid, high
}

func label(_ l: Level) -> String {
    switch l {
    case .low: return "low"
    case .mid: return "mid"
    case .high: return "high"
    }
}

func apply(_ f: (Int) -> Int, _ v: Int) -> Int {
    return f(v)
}

func divmod(_ a: Int, _ b: Int) -> (q: Int, r: Int)? {
    if b == 0 { return nil }
    return (a / b, a % b)
}

var v = Vec2(x: 2, y: 3)
v.scale(by: 2)
print("dot", v.dot(Vec2(x: 1, y: 1)))

let shapes = (Shape.circle(radius: 2), Shape.rect(w: 3, h: 4))
print("areas", shapes.0.area, shapes.1.area)

for raw in 1...4 {
    if let l = Level(rawValue: raw) {
        print(raw, label(l))
    } else {
        print(raw, "none")
    }
}

print("apply", apply({ $0 * $0 }, 7))
let name: String = "tiny"
print(name, name.count, name.isEmpty)

if let r = divmod(17, 5) {
    print("divmod", r.q, r.r)
}
print(divmod(1, 0) == nil)

var total = 0
var i = 0
while i < 10 {
    total += i
    i += 1
}
print("total", total)
