// The less common ones of C's functions for `Float`.
func asin<T: BinaryFloatingPoint>(_ x: T) -> T { return T(asin(Double(x))) }
func acos<T: BinaryFloatingPoint>(_ x: T) -> T { return T(acos(Double(x))) }
func atan<T: BinaryFloatingPoint>(_ x: T) -> T { return T(atan(Double(x))) }
func sinh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(sinh(Double(x))) }
func cosh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(cosh(Double(x))) }
func tanh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(tanh(Double(x))) }
func asinh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(asinh(Double(x))) }
func acosh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(acosh(Double(x))) }
func atanh<T: BinaryFloatingPoint>(_ x: T) -> T { return T(atanh(Double(x))) }
func exp2<T: BinaryFloatingPoint>(_ x: T) -> T { return T(exp2(Double(x))) }
func expm1<T: BinaryFloatingPoint>(_ x: T) -> T { return T(expm1(Double(x))) }
func log1p<T: BinaryFloatingPoint>(_ x: T) -> T { return T(log1p(Double(x))) }
func cbrt<T: BinaryFloatingPoint>(_ x: T) -> T { return T(cbrt(Double(x))) }
func fabs<T: BinaryFloatingPoint>(_ x: T) -> T { return T(fabs(Double(x))) }
func rint<T: BinaryFloatingPoint>(_ x: T) -> T { return T(rint(Double(x))) }
func nearbyint<T: BinaryFloatingPoint>(_ x: T) -> T { return T(nearbyint(Double(x))) }
func logb<T: BinaryFloatingPoint>(_ x: T) -> T { return T(logb(Double(x))) }
func fmin<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(fmin(Double(x), Double(y))) }
func fmax<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(fmax(Double(x), Double(y))) }
func fdim<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(fdim(Double(x), Double(y))) }
func copysign<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(copysign(Double(x), Double(y))) }
func remainder<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(remainder(Double(x), Double(y))) }
func scalbn<T: BinaryFloatingPoint>(_ x: T, _ n: Int) -> T { return T(scalbn(Double(x), n)) }
func ldexp<T: BinaryFloatingPoint>(_ x: T, _ n: Int) -> T { return T(ldexp(Double(x), n)) }
