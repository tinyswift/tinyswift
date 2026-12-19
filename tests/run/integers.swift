// Sized integers, Float, conversions, bitwise and wrapping operators.

let a: Int8 = 100
let b: UInt8 = 200
let c: Int16 = -30000
let d: UInt32 = 4_000_000_000
let e: Int64 = -9_223_372_036_854_775_808
let f: UInt64 = 18_446_744_073_709_551_615
let g: UInt = 42
print(a, b, c, d, e, f, g)
print(Int8.max, Int8.min, UInt8.max, Int16.min, UInt16.max)
print(Int32.max, UInt32.max, Int64.max, UInt64.max, Int.min)
print(Int.bitWidth, UInt8.bitWidth)

// Literals take their type from context.
let sum = b + 50
print(sum, b - 100, a / 3, a % 7)
let x: UInt16 = 0xFFFF
print(x, x / 2)

// Bitwise operators
let m: UInt8 = 0b1100_1010
print(m & 0x0F, m | 0x01, m ^ 0xFF, ~m)
print(1 << 10, 1024 >> 3, -16 >> 2, 5 & 3, 5 | 3, 5 ^ 3, ~5)
print(m << 1, m >> 4, m << 8, m >> 9)
let s: Int8 = -128
print(s >> 1, s >> 10, s << 1)
print(1 << -2, 8 >> -1)
print(m &<< 9, m &>> 12)

// Wrapping arithmetic
print(b &+ 100, UInt8(0) &- 1, Int8.max &+ 1, Int8.min &- 1, a &* 3)
print(Int.max &+ 1 == Int.min)

// Compound assignment
var v: UInt32 = 1
v <<= 31
print(v)
v >>= 30
print(v)
v |= 0b1000
v &= 0b1010
v ^= 1
print(v)
var w: Int16 = 300
w &*= 300
print(w)
w &+= 1
w &-= 2
print(w)
v += 7
print(v)

// Conversions
let big = 1000
print(Int8(100), UInt8(255), Int16(big), UInt64(big) * 2)
print(Int(a) + Int(b), Double(b) / 3, Float(b) / 3)
print(Int8(truncatingIfNeeded: 300), UInt8(truncatingIfNeeded: -1), Int32(truncatingIfNeeded: UInt64.max))
print(Int(3.99), Int(-3.99), UInt8(200.5), Int8(Float(-12.7)))
print(UInt(Int.max) + 1)

// Float
let p: Float = 0.1
print(p, p + 0.2, Float(1) / 3, Float.pi, Double.pi)
print(Float(16777216), Float(33554432), Float(1e8), Float(1.5e-5))
print(1e15, 1e16, 2e16, 0.0001, 0.00001)
let q: Float = 2.5
print(q * 2, -q, abs(-q), min(q, 1), max(q, 4))
print(Float.infinity, -Double.infinity)

// Comparisons and ranges over sized integers
let lo: UInt8 = 250
var total: UInt = 0
for i in lo...UInt8.max {
    total += UInt(i)
}
print(total)
let start: Int8 = -2
for i in start..<2 {
    print(i, terminator: " ")
}
print()
print(b > 100, a < 0, d == 4_000_000_000, f != 0)

func describe(_ n: UInt8) -> String {
    switch n {
    case 0: return "zero"
    case 1...9: return "small"
    default: return "large"
    }
}
print(describe(0), describe(5), describe(200))

struct Pixel {
    var r: UInt8
    var g: UInt8
    var b: UInt8
    var packed: UInt32 { UInt32(r) << 16 | UInt32(g) << 8 | UInt32(b) }
}
let px = Pixel(r: 0x12, g: 0x34, b: 0x56)
print(px, px.packed)
