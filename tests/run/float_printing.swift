// Swift prints the shortest digits that read back as the same value.
// These cover the edges: subnormals, powers of two (where the gap below
// is narrower), the switch to exponential notation, and Float.

func doubles() {
    print(0.1, 0.2, 0.1 + 0.2, 1.0 / 3.0, 2.0 / 3.0)
    print(5e-324, 1e-323, 2.2250738585072009e-308, 2.2250738585072014e-308)
    print(1.7976931348623157e308, 8.98846567431158e307, 4.4501477170144023e-308)
    print(9007199254740992.0, 9007199254740994.0, 4503599627370496.5, 1e15, 1e16, 1e17)
    print(0.0001, 0.00001, 0.000123456, 123456.789, 1e21, 1e22, 1e23)
    print(2.0, 1024.0, 0.5, 0.25, 0.125, 1.0 / 1024.0, 1.0 / 1048576.0)
    print(-1.5, -0.0, 3.141592653589793, 2.718281828459045, 1.4142135623730951)
    print(123456789012345.67, 0.30000000000000004, 1e-10, 299792458.0)
}

func floats() {
    let third: Float = 1.0 / 3.0
    let big: Float = 16777216.0
    let tiny: Float = 1e-45
    print(Float(0.1), third, big, big + 1.0, big * 2.0, tiny, Float(1.17549435e-38))
    print(Float(3.4028235e38), Float(0.00001), Float(65504.0), Float(-2.5), Float(1e10))
    print(Double(Float(0.1)), Float(Double(0.1)))
}

doubles()
floats()
let tenth: Float = 0.1
print(Double(tenth))
