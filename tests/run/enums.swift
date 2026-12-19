enum Direction {
    case north, south
    case east
    case west

    func opposite() -> Direction {
        switch self {
        case .north: return .south
        case .south: return .north
        case .east: return .west
        case .west: return .east
        }
    }

    mutating func turnAround() {
        self = opposite()
    }
}

enum Shape {
    case circle(radius: Double)
    case rect(width: Double, height: Double)
    case point

    func area() -> Double {
        switch self {
        case .circle(let r):
            return 3.0 * r * r
        case let .rect(w, h):
            return w * h
        case .point:
            return 0
        }
    }
}

enum Planet: Int {
    case mercury = 1, venus, earth
    case mars = 10
}

enum Token: String {
    case plus = "+"
    case minus
}

var d = Direction.north
print(d, d.opposite())
d.turnAround()
print(d == .south, d != Direction.south)
let shapes = 3
for i in 0..<shapes {
    var s = Shape.point
    if i == 0 { s = .circle(radius: 2) }
    if i == 1 { s = Shape.rect(width: 2, height: 5) }
    print(s, s.area())
}
print(Planet.earth.rawValue, Planet.mars.rawValue, Token.plus.rawValue, Token.minus.rawValue)

func classify(_ n: Int) -> String {
    switch n {
    case 0:
        return "zero"
    case 1, 2, 3:
        return "small"
    case 4..<10:
        return "medium"
    case let x where x < 0:
        return "negative"
    default:
        return "large"
    }
}
print(classify(0), classify(2), classify(7), classify(-5), classify(100))

func describe(_ s: Shape) {
    switch s {
    case .circle(let r) where r > 10:
        print("big circle")
    case .circle:
        print("circle")
    case .rect(let w, let h) where w == h:
        print("square \(w)")
    default:
        print("other")
    }
}
describe(.circle(radius: 20))
describe(.circle(radius: 1))
describe(.rect(width: 3, height: 3))
describe(.point)

// `break` inside a switch exits the switch, not the loop.
var count = 0
for i in 0..<5 {
    switch i % 2 {
    case 0:
        break
    default:
        count += 1
    }
}
print(count)

let flag = true
switch flag {
case true: print("yes")
case false: print("no")
}

let word = "b"
switch word {
case "a": print("A")
case "b": print("B")
default: print("?")
}

// Nested values print module-qualified, like Swift's debugDescription.
struct Car {
    var heading: Direction
    var name: String
}
enum Box {
    case wrap(Car)
}
let car = Car(heading: .east, name: "zoom")
print(car)
print(Box.wrap(car))
