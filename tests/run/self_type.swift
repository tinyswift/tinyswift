// `Self` in member signatures names the enclosing type.
struct Point {
    var x: Int
    var y: Int

    static func origin() -> Self {
        Self(x: 0, y: 0)
    }

    func moved(by d: Int) -> Self {
        Point(x: x + d, y: y + d)
    }

    func same(as other: Self) -> Bool {
        x == other.x && y == other.y
    }
}

enum Light {
    case red, green

    func next() -> Self {
        switch self {
        case .red:
            return .green
        case .green:
            return .red
        }
    }
}

final class Counter {
    var count = 0

    func bumped() -> Self {
        count += 1
        return self
    }
}

let p = Point.origin().moved(by: 2)
print(p.x, p.y, p.same(as: Point(x: 2, y: 2)))
print(Light.red.next(), Light.red.next().next())
let c = Counter()
print(c.bumped().bumped().count)
