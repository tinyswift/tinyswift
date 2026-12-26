// expect-error: 6:8: type 'S' does not conform to protocol 'P'
protocol P {
    func bump(_ x: inout Int)
}

struct S: P {
    func bump(_ x: Int) {}
}
