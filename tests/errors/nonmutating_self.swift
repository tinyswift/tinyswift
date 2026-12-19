struct P {
    var x: Int
    func bump() {
        x += 1
    }
}
// expect-error: 4:9: cannot assign to property: 'self' is immutable
