// C's functions for `Float`: a literal goes to those for `Double`.
func floor<T: BinaryFloatingPoint>(_ x: T) -> T { return T(floor(Double(x))) }
func ceil<T: BinaryFloatingPoint>(_ x: T) -> T { return T(ceil(Double(x))) }
func round<T: BinaryFloatingPoint>(_ x: T) -> T { return T(round(Double(x))) }
func trunc<T: BinaryFloatingPoint>(_ x: T) -> T { return T(trunc(Double(x))) }
func sqrt<T: BinaryFloatingPoint>(_ x: T) -> T { return T(sqrt(Double(x))) }
func exp<T: BinaryFloatingPoint>(_ x: T) -> T { return T(exp(Double(x))) }
func log<T: BinaryFloatingPoint>(_ x: T) -> T { return T(log(Double(x))) }
func log2<T: BinaryFloatingPoint>(_ x: T) -> T { return T(log2(Double(x))) }
func log10<T: BinaryFloatingPoint>(_ x: T) -> T { return T(log10(Double(x))) }
func sin<T: BinaryFloatingPoint>(_ x: T) -> T { return T(sin(Double(x))) }
func cos<T: BinaryFloatingPoint>(_ x: T) -> T { return T(cos(Double(x))) }
func tan<T: BinaryFloatingPoint>(_ x: T) -> T { return T(tan(Double(x))) }
func pow<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(pow(Double(x), Double(y))) }
func atan2<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(atan2(Double(x), Double(y))) }
func hypot<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(hypot(Double(x), Double(y))) }
func fmod<T: BinaryFloatingPoint>(_ x: T, _ y: T) -> T { return T(fmod(Double(x), Double(y))) }
