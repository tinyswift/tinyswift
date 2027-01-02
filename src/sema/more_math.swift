// C's functions on numbers that few programs need, and its constants.
#if !os(WASI)
@_extern(c) func asin(_ x: Double) -> Double
@_extern(c) func acos(_ x: Double) -> Double
@_extern(c) func atan(_ x: Double) -> Double
@_extern(c) func sinh(_ x: Double) -> Double
@_extern(c) func cosh(_ x: Double) -> Double
@_extern(c) func tanh(_ x: Double) -> Double
@_extern(c) func asinh(_ x: Double) -> Double
@_extern(c) func acosh(_ x: Double) -> Double
@_extern(c) func atanh(_ x: Double) -> Double
@_extern(c) func exp2(_ x: Double) -> Double
@_extern(c) func expm1(_ x: Double) -> Double
@_extern(c) func log1p(_ x: Double) -> Double
@_extern(c) func cbrt(_ x: Double) -> Double
#endif
func fabs(_ x: Double) -> Double { return abs(x) }
func lround(_ x: Double) -> Int { return Int(x.rounded()) }
func llround(_ x: Double) -> Int64 { return Int64(x.rounded()) }
func lrint(_ x: Double) -> Int { return Int(x.rounded(.toNearestOrEven)) }
func llrint(_ x: Double) -> Int64 { return Int64(x.rounded(.toNearestOrEven)) }
func rint(_ x: Double) -> Double { return x.rounded(.toNearestOrEven) }
func nearbyint(_ x: Double) -> Double { return x.rounded(.toNearestOrEven) }
func fmin(_ x: Double, _ y: Double) -> Double { return x != x || y < x ? y : x }
func fmax(_ x: Double, _ y: Double) -> Double { return x != x || y > x ? y : x }
func fdim(_ x: Double, _ y: Double) -> Double { return x != x || y != y ? .nan : x > y ? x - y : 0 }
func copysign(_ x: Double, _ y: Double) -> Double {
    return (x.sign == .minus) == (y.sign == .minus) ? x : -x
}
func remainder(_ x: Double, _ y: Double) -> Double { return x.remainder(dividingBy: y) }
func scalbn(_ x: Double, _ n: Int) -> Double { return Double(sign: .plus, exponent: n, significand: x) }
func ldexp(_ x: Double, _ n: Int) -> Double { return Double(sign: .plus, exponent: n, significand: x) }
func logb(_ x: Double) -> Double {
    return x == 0 ? -.infinity : x != x ? x : abs(x) == .infinity ? .infinity : Double(x.exponent)
}
func ilogb(_ x: Double) -> Int { return x.exponent }
func modf(_ x: Double) -> (Double, Double) {
    let whole = x.rounded(.towardZero)
    return x - x != 0 ? (x, 0) : (whole, x - whole)
}
func frexp(_ x: Double) -> (Double, Int) {
    return x - x != 0 || x == 0 ? (x, 0) : (x.sign == .minus ? -x.significand / 2 : x.significand / 2, x.exponent + 1)
}
var M_E: Double { return 2.718281828459045 }
var M_LOG2E: Double { return 1.4426950408889634 }
var M_LOG10E: Double { return 0.4342944819032518 }
var M_LN2: Double { return 0.6931471805599453 }
var M_LN10: Double { return 2.302585092994046 }
var M_PI: Double { return 3.141592653589793 }
var M_PI_2: Double { return 1.5707963267948966 }
var M_PI_4: Double { return 0.7853981633974483 }
var M_1_PI: Double { return 0.3183098861837907 }
var M_2_PI: Double { return 0.6366197723675814 }
var M_2_SQRTPI: Double { return 1.1283791670955126 }
var M_SQRT2: Double { return 1.4142135623730951 }
var M_SQRT1_2: Double { return 0.7071067811865476 }
