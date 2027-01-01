// C's functions on numbers, for `Double` and `Float`, and its constants.
import Foundation

func show(_ values: Double...) {
    print(values.map { String(format: "%.9g", $0) }.joined(separator: " "))
}
show(pow(2, 0.5), exp(1.5), log(10), log2(10), log10(2), sin(2), cos(2), tan(2), atan2(1, -2), hypot(1, 2), fmod(7.5, 2))
show(asin(0.25), acos(0.25), atan(3), sinh(1.5), cosh(1.5), tanh(1.5), asinh(2), acosh(2), atanh(0.25))
show(exp2(0.5), expm1(1e-5), log1p(1e-5), cbrt(10), cbrt(-27))
show(sin(1e22), cos(-1e6), tan(.pi / 4), exp(-700), pow(1.0001, 1e5), pow(-2, 3), pow(-8, -1))
print(pow(2, 10), exp(0), log(1), log2(1024), log10(1e6), exp2(-3), cbrt(8), hypot(3, 4), atan2(0, 1), fmod(-7, 2))
print(pow(0, -1), pow(-1, 0.5).isNaN, log(0), log(-1).isNaN, exp(1000), exp(-1000), asin(2).isNaN, atan(.infinity) == .pi / 2)
print(fabs(-2.5), rint(2.5), nearbyint(3.5), fmin(1, 2), fmax(1, .nan), fdim(5, 3), copysign(3, -0.0), remainder(7, 4))
print(scalbn(1.5, 3), ldexp(0.75, 4), logb(10), modf(3.25), modf(-3.25), frexp(6.0))
print(M_PI, M_E, M_SQRT2, M_PI_2)

// With `Float`, where a literal goes along.
let half: Float = 0.5
print(type(of: sin(half)), type(of: pow(half, 2)), type(of: sin(2)), pow(half, 2), sqrt(half * 8), floor(half + 1), fabs(-half))
print(abs(sin(half) - 0.4794255) < 1e-6, abs(atan(half) - 0.4636476) < 1e-6, [half, 1].map(ceil), fmax(half, 3))
let points: [Float] = [0, 1, 4]
print(points.map { sqrt($0) }, points.map { pow($0, 0.5) }.reduce(0, +))
