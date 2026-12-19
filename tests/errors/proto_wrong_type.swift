// expect-error: 5:8: type 'Square' does not conform to protocol 'Shape'
protocol Shape {
    func area() -> Double
}
struct Square: Shape {
    var side: Int
    func area() -> Int {
        return side * side
    }
}
