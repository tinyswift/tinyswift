// `Int128` and `UInt128`.

let big = Int128(1) << 100
print(big, -big)
print(Int128.max, Int128.min)
print(UInt128.max)

func factorial(_ n: Int) -> UInt128 {
    var product: UInt128 = 1
    for i in 1...n { product *= UInt128(i) }
    return product
}
let product = factorial(34)
print(product, String(product, radix: 16), String(product, radix: 36, uppercase: true))

func multiply(_ a: UInt64, _ b: UInt64, modulo m: UInt64) -> UInt64 {
    UInt64(UInt128(a) * UInt128(b) % UInt128(m))
}
func power(_ base: UInt64, _ exponent: UInt64, modulo m: UInt64) -> UInt64 {
    var (result, base, exponent): (UInt64, UInt64, UInt64) = (1, base % m, exponent)
    while exponent > 0 {
        if exponent & 1 == 1 { result = multiply(result, base, modulo: m) }
        base = multiply(base, base, modulo: m)
        exponent >>= 1
    }
    return result
}
print(power(3, 1_000_000_007, modulo: 18_446_744_073_709_551_557))

print(product / big.magnitude, product % 1_000_000_007)
print(big / -7, big % -7, -big / 7, -big % 7)
let parts = product.quotientAndRemainder(dividingBy: 12_345_678_901_234_567)
print(parts.quotient, parts.remainder)

// From and to text and other numbers.
print(Int128("-170141183460469231731687303715884105728")! == .min, UInt128("ff", radix: 16)!)
print(Int128("x") == nil, UInt128("340282366920938463463374607431768211456") == nil, UInt128("-1") == nil)
print(Int(exactly: big) == nil, Int(big >> 90), Int64(clamping: big), UInt8(truncatingIfNeeded: big + 300))
print(Double(big), Double(-big), Int128(1e20), Int128(exactly: 5)!, UInt128(clamping: -5))
print(Int128(truncatingIfNeeded: UInt128.max), UInt128(truncatingIfNeeded: -1) == .max)

// Comparing, and bits.
print(big > 0, [big, 3, -5].sorted(), Set([big, big]).count, max(big, 7) == big)
print(big.leadingZeroBitCount, big.trailingZeroBitCount, (big - 1).nonzeroBitCount, Int128.bitWidth)
var bits: Int128 = 5
bits += 3
bits <<= 70
bits |= 1
print(bits, ~bits, -bits >> 3, bits & 0xff, bits ^ bits, bits.isMultiple(of: 3))

// Overflow.
let (sum, overflow) = Int128.max.addingReportingOverflow(1)
print(sum == .min, overflow, Int128.max &+ 1 == .min, UInt128.max &* 3)
print(Int128.min.multipliedReportingOverflow(by: -1).overflow, UInt128(5).subtractingReportingOverflow(6).overflow)
let wide = UInt128.max.multipliedFullWidth(by: 3)
print(wide.high, wide.low)
print((big * 2).magnitude, abs(-big), big.signum(), (-big).signum())
