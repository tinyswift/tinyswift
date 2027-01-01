// C's functions on numbers, for `Double` and `Float`, and its constants.
import Foundation

func show(_ values: Double...) {
    print(values.map { String(format: "%.9g", $0) }.joined(separator: " "))
}
show(pow(2, 0.5), exp(1.5), log(10), log2(10), log10(2), sin(2), cos(2), tan(2), atan2(1, -2), hypot(1, 2), fmod(7.5, 2))
show(asin(0.25), acos(0.25), atan(3), sinh(1.5), cosh(1.5), tanh(1.5), asinh(2), acosh(2), atanh(0.25))
show(exp2(0.5), expm1(1e-5), log1p(1e-5), cbrt(10), cbrt(-27))
show(sin(1e22), cos(-1e6), tan(.pi / 4), exp(-700), pow(1.0001, 1e5), pow(-2, 3), pow(-8, -1))
// (Swift takes no whole numbers where it can't tell which type is meant.)
print(pow(2.0, 10.0), exp(0.0), log(1.0), log2(1024.0), log10(1e6), exp2(-3.0), cbrt(8.0), hypot(3.0, 4.0))
print(atan2(0.0, 1.0), fmod(-7.0, 2.0), pow(0.0, -1.0), pow(-1.0, 0.5).isNaN, log(0.0), log(-1.0).isNaN)
print(exp(1000.0), exp(-1000.0), asin(2.0).isNaN, atan(Double.infinity) == Double.pi / 2)
print(fabs(-2.5), rint(2.5), nearbyint(3.5), fmin(1.0, 2.0), fmax(1.0, Double.nan), fdim(5.0, 3.0))
print(copysign(3.0, -0.0), remainder(7.0, 4.0))
print(scalbn(1.5, 3), ldexp(0.75, 4), logb(10.0), modf(3.25), modf(-3.25), frexp(6.0))
print(M_PI, M_E, M_SQRT2, M_PI_2)

// With `Float`, where a literal goes along.
let half: Float = 0.5
print(type(of: sin(half)), type(of: pow(half, 2)), type(of: sin(2.0)), pow(half, 2), sqrt(half * 8), floor(half + 1), fabs(-half))
print(abs(sin(half) - 0.4794255) < 1e-6, abs(atan(half) - 0.4636476) < 1e-6, [half, 1].map(ceil), fmax(half, 3))
let points: [Float] = [0, 1, 4]
print(points.map { sqrt($0) }, points.map { pow($0, 0.5) }.reduce(0, +))
