// Methods and properties that a protocol extension adds can be used on an
// `any P` value, like the protocol's requirements.

protocol Shape {
    var name: String { get }
    func area() -> Double
}

extension Shape {
    func describe() -> String {
        return "\(name) with area \(area())"
    }

    var doubled: Double {
        return area() * 2
    }

    func scaled(by k: Double) -> Double {
        return area() * k
    }
}

struct Square: Shape {
    let side: Double
    var name: String {
        return "square"
    }

    func area() -> Double {
        return side * side
    }
}

final class Circle: Shape {
    let r: Double
    init(r: Double) {
        self.r = r
    }

    var name: String {
        return "circle"
    }

    func area() -> Double {
        return 3 * r * r
    }
}

let shapes: [any Shape] = [Square(side: 2), Circle(r: 1)]
for s in shapes {
    print(s.describe(), s.doubled, s.scaled(by: 0.5))
}
