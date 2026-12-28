// expect-error: 5:11: type 'Array<Int>' does not conform to protocol 'Shape'
protocol Shape {
    func area() -> Int
}
extension Array: Shape {}
let shape: any Shape = [1]
