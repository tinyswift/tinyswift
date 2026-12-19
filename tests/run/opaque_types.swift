protocol Shape {
    func area() -> Double
    var name: String { get }
}

struct Circle: Shape {
    let radius: Double
    func area() -> Double { 3.0 * radius * radius }
    var name: String { "circle" }
}

struct Square: Shape {
    let side: Double
    func area() -> Double { side * side }
    var name: String { "square" }
}

func unitCircle() -> some Shape {
    Circle(radius: 1.0)
}

func bigSquare(_ side: Double) -> some Shape {
    if side < 10.0 {
        return Square(side: 10.0)
    }
    return Square(side: side)
}

// One opaque function may return another's result.
func wrapped() -> some Shape {
    return unitCircle()
}

func describe(_ s: some Shape) -> String {
    "\(s.name) with area \(s.area())"
}

func larger(_ a: some Shape, _ b: some Shape) -> Double {
    max(a.area(), b.area())
}

struct Canvas {
    var scale: Double
    var main: some Shape { Square(side: scale) }
    func make() -> some Shape { Circle(radius: scale) }
}

func counter() -> some Equatable {
    42
}

let base = 2.0
func scaled() -> some Shape {
    Square(side: base * 3.0)
}

print(describe(unitCircle()))
print(describe(bigSquare(4.0)))
print(describe(bigSquare(12.0)))
print(describe(wrapped()))
print(larger(unitCircle(), bigSquare(1.0)))
let c = Canvas(scale: 2.0)
print(describe(c.main), describe(c.make()))
print(counter() == counter())
print(describe(scaled()))
let shapes = [bigSquare(1.0), bigSquare(20.0)]
for s in shapes {
    print(s.name, s.area())
}

final class Factory {
    var made = 0
    func build() -> some Shape {
        made += 1
        return Circle(radius: Double(made))
    }
}

enum Kind {
    case small, large
    func shape() -> some Shape {
        switch self {
        case .small: return Square(side: 1.0)
        case .large: return Square(side: 5.0)
        }
    }
}

let f = Factory()
print(describe(f.build()), describe(f.build()), f.made)
print(Kind.small.shape().area(), Kind.large.shape().name)
