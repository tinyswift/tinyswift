// Computed properties, custom initializers, static members and typealias.

typealias Number = Int

struct Rect {
    var width: Number
    var height: Number

    var area: Int { width * height }

    var perimeter: Int {
        get { return 2 * (width + height) }
    }

    var side: Int {
        get { width }
        set { width = newValue; height = newValue }
    }

    static let unit = Rect(side: 1)
    static var created = 0

    init(width: Int, height: Int) {
        self.width = width
        self.height = height
        Rect.created += 1
    }

    init(side: Int) {
        self.init(width: side, height: side)
    }

    static func square(_ n: Int) -> Rect {
        return Rect(side: n)
    }

    static var description: String { "a rectangle" }

    func scaled(by k: Int) -> Rect {
        return Rect(width: width * k, height: height * k)
    }
}

let r = Rect(width: 3, height: 4)
print(r.area, r.perimeter)
var s = Rect.square(5)
print(s.area)
s.side = 7
print(s.width, s.height, s.area)
s.side += 1
print(s.side)
print(Rect.unit.area, Rect.description)
print(r.scaled(by: 2).area)
print(Rect.created)

struct Counter {
    let start: Int
    var count = 0
    static var instances = 0

    init(start: Int) {
        self.start = start
        count = start
        Counter.instances += 1
    }

    mutating func tick() {
        count += 1
    }

    var isEven: Bool { count % 2 == 0 }
}

var c = Counter(start: 10)
c.tick()
print(c.count, c.isEven, c.start)
_ = Counter(start: 0)
print(Counter.instances)

enum Direction {
    case north, east, south, west

    init(degrees: Int) {
        switch degrees {
        case 0..<90: self = .north
        case 90..<180: self = .east
        case 180..<270: self = .south
        default: self = .west
        }
    }

    var opposite: Direction {
        switch self {
        case .north: return .south
        case .east: return .west
        case .south: return .north
        case .west: return .east
        }
    }

    static var all: Int { 4 }
}

let d = Direction(degrees: 100)
print(d, d.opposite, Direction.all)

struct Temperature {
    var celsius: Double
    var fahrenheit: Double {
        get { celsius * 9 / 5 + 32 }
        set(f) { celsius = (f - 32) * 5 / 9 }
    }
}

var t = Temperature(celsius: 100)
print(t.fahrenheit)
t.fahrenheit = 32
print(t.celsius)
