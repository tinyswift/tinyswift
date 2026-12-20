protocol Shape {
    var name: String { get }
    func area() -> Double
}

func totalArea(_ shapes: [any Shape]) -> Double {
    var t = 0.0
    for s in shapes {
        t += s.area()
    }
    return t
}
