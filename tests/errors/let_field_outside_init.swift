struct P {
    let x: Int
    init(x: Int) { self.x = x }
    mutating func reset() {
        x = 0
    }
}
// expect-error: 5:9: cannot assign to property: 'x' is a 'let' constant
