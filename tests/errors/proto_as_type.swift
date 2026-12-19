// expect-error: 5:16: use of protocol 'Shape' as a type must be written 'any Shape'
protocol Shape {
    func area() -> Double
}
func show(_ s: Shape) {
}
