// swift-flags: -enable-experimental-feature Extern -lm
// C functions, declared with @_extern(c) and called directly.
@_extern(c, "abs") func cAbs(_ x: Int32) -> Int32
@_extern(c) func labs(_ x: Int) -> Int
@_extern(c) func sqrt(_ x: Double) -> Double
@_extern(c) func floor(_ x: Double) -> Double
@_extern(c) func ceil(_ x: Double) -> Double
@_extern(c) func fabs(_ x: Double) -> Double
@_extern(c) func atoi(_: UnsafeMutableRawPointer?) -> Int32
@_extern(c) func memchr(_: UnsafeMutableRawPointer?, _: Int32, _ n: Int) -> UnsafeMutableRawPointer?

func hypotenuse(_ a: Double, _ b: Double) -> Double {
    return sqrt(a * a + b * b)
}

let small: Int32 = -42
print(cAbs(small), cAbs(7), labs(-1234567890123))
print(sqrt(2.0), hypotenuse(3, 4))
print(floor(-2.5), ceil(-2.5), fabs(-0.25))
var total: Int32 = 0
for i in -3...3 {
    total += cAbs(Int32(i))
}
print("total \(total)")
let absFn: (Int32) -> Int32 = cAbs
print(absFn(-5))

let digits = UnsafeMutablePointer<UInt8>.allocate(capacity: 3)
digits[0] = 52
digits[1] = 50
digits[2] = 0
let text = UnsafeMutableRawPointer(digits)
print(atoi(text), memchr(text, 51, 3) == nil, memchr(text, 50, 3) != nil)
digits.deallocate()
