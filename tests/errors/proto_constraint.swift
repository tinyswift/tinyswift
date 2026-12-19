// expect-error: 8:7: global function 'total' requires that 'Int' conform to 'Shape'
protocol Shape {
    func area() -> Double
}
func total<S: Shape>(_ s: S) -> Double {
    return s.area()
}
print(total(3))
