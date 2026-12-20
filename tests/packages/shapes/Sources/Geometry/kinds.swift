struct Circle: Shape {
    let radius: Double
    var name: String { "circle" }
    func area() -> Double { 3.0 * radius * radius }
}

struct Rect: Shape {
    let width: Double
    let height: Double
    var name: String { "rect" }
    func area() -> Double { width * height }
}

struct Square: Shape {
    let side: Double
    var name: String { "square" }
    func area() -> Double { Rect(width: side, height: side).area() }
}
