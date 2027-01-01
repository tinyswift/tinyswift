// C's functions on numbers where there is no C library: in WebAssembly.
// They work with sums of two `Double`s (`hi + lo`, where `lo` is at most half
// a unit in the last place of `hi`), so that the results are nearly always the
// closest `Double`s.
#if os(WASI)
struct __Wide {
    let hi: Double
    let lo: Double
    init(_ hi: Double, _ lo: Double) {
        self.hi = hi
        self.lo = lo
    }
}

func __tsmSum(_ a: Double, _ b: Double) -> __Wide {
    let s = a + b
    let t = s - a
    return __Wide(s, (a - (s - t)) + (b - t))
}

// The same where `a` is the larger one.
func __tsmQuickSum(_ a: Double, _ b: Double) -> __Wide {
    let s = a + b
    return __Wide(s, b - (s - a))
}

func __tsmProduct(_ a: Double, _ b: Double) -> __Wide {
    let p = a * b
    let s = a * 134217729.0
    let t = b * 134217729.0
    let ah = s - (s - a)
    let bh = t - (t - b)
    let al = a - ah
    let bl = b - bh
    return __Wide(p, ((ah * bh - p) + ah * bl + al * bh) + al * bl)
}

func __tsmAdd(_ a: __Wide, _ b: __Wide) -> __Wide {
    let s = __tsmSum(a.hi, b.hi)
    return __tsmQuickSum(s.hi, s.lo + (a.lo + b.lo))
}

func __tsmMultiply(_ a: __Wide, _ b: __Wide) -> __Wide {
    let p = __tsmProduct(a.hi, b.hi)
    return __tsmQuickSum(p.hi, p.lo + (a.hi * b.lo + a.lo * b.hi))
}

func __tsmDivide(_ a: __Wide, _ b: __Wide) -> __Wide {
    let q = a.hi / b.hi
    let p = __tsmMultiply(b, __Wide(q, 0))
    let rest = ((a.hi - p.hi) - p.lo) + a.lo
    return __tsmQuickSum(q, rest / b.hi)
}

func __tsmRoot(_ a: __Wide) -> __Wide {
    if a.hi <= 0 {
        return __Wide(0, 0)
    }
    let r = a.hi.squareRoot()
    let p = __tsmProduct(r, r)
    return __tsmQuickSum(r, (((a.hi - p.hi) - p.lo) + a.lo) / (2 * r))
}

// `x` times two to the power of `n`.
func __tsmScale(_ x: Double, _ n: Int) -> Double {
    var x = x
    var n = n
    while n > 1023 {
        x *= 0x1p1023
        n -= 1023
    }
    while n < -969 {
        x *= 0x1p-969
        n += 969
    }
    return x * Double(bitPattern: UInt64(n + 1023) << 52)
}

// e to the power of `x`, without the power of two that it returns, too.
func __tsmExp(_ x: __Wide) -> (__Wide, Int) {
    let k = (x.hi * 1.4426950408889634).rounded()
    let r = __tsmSum(x.hi - k * 0.6931471805601177, k * 1.7239444525614835e-13)
    let h = __tsmQuickSum(r.hi, r.lo + x.lo)
    let a = h.hi
    var s = 1.0 / 87178291200.0
    s = s * a + 1.0 / 6227020800.0
    s = s * a + 1.0 / 479001600.0
    s = s * a + 1.0 / 39916800.0
    s = s * a + 1.0 / 3628800.0
    s = s * a + 1.0 / 362880.0
    s = s * a + 1.0 / 40320.0
    s = s * a + 1.0 / 5040.0
    s = s * a + 1.0 / 720.0
    s = s * a + 1.0 / 120.0
    s = s * a + 1.0 / 24.0
    s = s * a + 1.0 / 6.0
    let square = __tsmProduct(a, a)
    let cube = square.hi * a * s
    let more = __tsmSum(a, square.hi / 2)
    let low = more.lo + (cube + (h.lo + a * h.lo + square.lo / 2))
    let one = __tsmSum(1, more.hi)
    return (__tsmQuickSum(one.hi, one.lo + low), Int(k))
}

// The natural logarithm of `x`, which is positive and finite.
func __tsmLog(_ x: Double) -> (__Wide, Int) {
    var k = 0
    var x = x
    if x < 0x1p-1022 {
        x *= 0x1p54
        k = -54
    }
    k += Int(x.bitPattern >> 52) - 1023
    var m = Double(bitPattern: x.bitPattern & 0xFFFFFFFFFFFFF | 0x3FF0000000000000)
    if m > 1.4142135623730951 {
        m /= 2
        k += 1
    }
    let f = m - 1
    if f == 0 {
        return (__Wide(0, 0), k)
    }
    let s = __tsmDivide(__Wide(f, 0), __tsmSum(2, f))
    let z = __tsmMultiply(s, s)
    let a = z.hi
    var t = 1.0 / 27.0
    t = t * a + 1.0 / 25.0
    t = t * a + 1.0 / 23.0
    t = t * a + 1.0 / 21.0
    t = t * a + 1.0 / 19.0
    t = t * a + 1.0 / 17.0
    t = t * a + 1.0 / 15.0
    t = t * a + 1.0 / 13.0
    t = t * a + 1.0 / 11.0
    t = t * a + 1.0 / 9.0
    t = t * a + 1.0 / 7.0
    let fifth = __tsmAdd(__Wide(0.2, -1.1102230246251566e-17), __tsmProduct(t, a))
    let third = __tsmAdd(__Wide(0.3333333333333333, 1.850371707708594e-17), __tsmMultiply(fifth, z))
    let rest = __tsmMultiply(__tsmMultiply(third, z), s)
    let all = __tsmAdd(s, rest)
    return (__Wide(2 * all.hi, 2 * all.lo), k)
}

func __tsmFullLog(_ x: Double) -> __Wide {
    let (m, k) = __tsmLog(x)
    let k2 = __tsmQuickSum(Double(k) * 0.6931471805601177, Double(k) * -1.7239444525614835e-13)
    return k == 0 ? m : __tsmAdd(k2, m)
}

func __tsmFinish(_ x: (__Wide, Int)) -> Double {
    return __tsmScale(x.0.hi, x.1)
}

func exp(_ x: Double) -> Double {
    if x != x || x > 710 || x < -750 {
        return x != x ? x : x > 0 ? .infinity : 0
    }
    return __tsmFinish(__tsmExp(__Wide(x, 0)))
}

func exp2(_ x: Double) -> Double {
    if x != x || x > 1025 || x < -1080 {
        return x != x ? x : x > 0 ? .infinity : 0
    }
    let k = x.rounded()
    let p = __tsmExp(__tsmMultiply(__Wide(0.6931471805599453, 2.3190468138462996e-17), __Wide(x - k, 0)))
    return __tsmScale(p.0.hi, p.1 + Int(k))
}

func expm1(_ x: Double) -> Double {
    if x != x || x > 710 || x == 0 {
        return x > 0 ? .infinity : x
    }
    if x < -40 {
        return -1
    }
    if abs(x) < 1e-5 {
        return x + x * x / 2 + x * x * x / 6
    }
    let (e, k) = __tsmExp(__Wide(x, 0))
    if k > 60 {
        return __tsmScale(e.hi, k)
    }
    let p = __tsmScale(1, k)
    let r = __tsmAdd(__Wide(e.hi * p, e.lo * p), __Wide(-1, 0))
    return r.hi
}

func __tsmHasLog(_ x: Double) -> Bool {
    return x > 0 && x < .infinity
}

func __tsmNoLog(_ x: Double) -> Double {
    return x == 0 ? -.infinity : x < 0 ? .nan : x
}

func log(_ x: Double) -> Double {
    return __tsmHasLog(x) ? __tsmFullLog(x).hi : __tsmNoLog(x)
}

func log2(_ x: Double) -> Double {
    if !__tsmHasLog(x) {
        return __tsmNoLog(x)
    }
    let (m, k) = __tsmLog(x)
    let r = __tsmMultiply(m, __Wide(1.4426950408889634, 2.0355273740931033e-17))
    return __tsmAdd(__Wide(Double(k), 0), r).hi
}

func log10(_ x: Double) -> Double {
    if !__tsmHasLog(x) {
        return __tsmNoLog(x)
    }
    return __tsmMultiply(__tsmFullLog(x), __Wide(0.4342944819032518, 1.098319650216765e-17)).hi
}

// The logarithm of `x.hi + x.lo`.
func __tsmLogOf(_ x: __Wide) -> __Wide {
    return __tsmAdd(__tsmFullLog(x.hi), __Wide(x.lo / x.hi, 0))
}

func log1p(_ x: Double) -> Double {
    return __tsmLog1p(x)
}

func __tsmLog1p(_ x: Double) -> Double {
    if x <= -1 || x == .infinity || x != x {
        return x == -1 ? -.infinity : x < -1 ? .nan : x
    }
    return abs(x) < 1e-17 ? x : __tsmLogOf(__tsmSum(1, x)).hi
}

func pow(_ x: Double, _ y: Double) -> Double {
    if y == 0 || x == 1 {
        return 1
    }
    if x != x || y != y {
        return .nan
    }
    let whole = y.rounded(.towardZero) == y
    let odd = whole && abs(y) < 0x1p53 && Int(y) & 1 == 1
    let a = abs(x)
    if a == 1 && (whole || y == .infinity || y == -.infinity) {
        return x < 0 && odd ? -1 : 1
    }
    if a == 0 || a == .infinity || y == .infinity || y == -.infinity {
        let grows = (a > 1) == (y > 0)
        let r = grows ? Double.infinity : 0
        return x.sign == .minus && odd ? -r : r
    }
    if x < 0 && !whole {
        return .nan
    }
    let l = __tsmMultiply(__tsmFullLog(a), __Wide(y, 0))
    let r = l.hi > 710 || l.hi != l.hi ? Double.infinity : l.hi < -750 ? 0 : __tsmFinish(__tsmExp(l))
    // (A huge exponent.)
    let sure = abs(y) > 1e300 ? ((a > 1) == (y > 0) ? Double.infinity : 0) : r
    return x < 0 && odd ? -sure : sure
}

func cbrt(_ x: Double) -> Double {
    if x == 0 || x != x || x == .infinity || x == -.infinity {
        return x
    }
    let l = __tsmDivide(__tsmFullLog(abs(x)), __Wide(3, 0))
    let r = __tsmFinish(__tsmExp(l))
    return x < 0 ? -r : r
}

func hypot(_ x: Double, _ y: Double) -> Double {
    let (a, b) = abs(x) < abs(y) ? (abs(y), abs(x)) : (abs(x), abs(y))
    if x == .infinity || x == -.infinity || y == .infinity || y == -.infinity {
        return .infinity
    }
    if a != a || b != b || b == 0 {
        return a + b
    }
    let n = a.exponent
    if b.exponent < n - 60 {
        return a + b
    }
    let (p, q) = (__tsmScale(a, -n), __tsmScale(b, -n))
    return __tsmScale(__tsmRoot(__tsmAdd(__tsmProduct(p, p), __tsmProduct(q, q))).hi, n)
}

func fmod(_ x: Double, _ y: Double) -> Double {
    return x.truncatingRemainder(dividingBy: y)
}

// The bits of 2 / pi after the point.
func __tsmTwoOverPi(_ i: Int) -> UInt64 {
    switch i {
    case 0: return 0xA2F9836E4E441529
    case 1: return 0xFC2757D1F534DDC0
    case 2: return 0xDB6295993C439041
    case 3: return 0xFE5163ABDEBBC561
    case 4: return 0xB7246E3A424DD2E0
    case 5: return 0x06492EEA09D1921C
    case 6: return 0xFE1DEB1CB129A73E
    case 7: return 0xE88235F52EBB4484
    case 8: return 0xE99C7026B45F7E41
    case 9: return 0x3991D639835339F4
    case 10: return 0x9C845F8BBDF9283B
    case 11: return 0x1FF897FFDE05980F
    case 12: return 0xEF2F118B5A0A6D1F
    case 13: return 0x6D367ECF27CB09B7
    case 14: return 0x4F463F669E5FEA2D
    case 15: return 0x7527BAC7EBE5F17B
    case 16: return 0x3D0739F78A5292EA
    case 17: return 0x6BFB5FB11F8D5D08
    case 18: return 0x56033046FC7B6BAB
    default: return 0xF0CFBC209AF4361D
    }
}

// What is left of the finite number `x` after the closest multiple of pi / 2,
// and which multiple that is, modulo 4.
func __tsmQuarter(_ x: Double) -> (__Wide, Int) {
    if abs(x) <= 0.7853981633974483 {
        return (__Wide(x, 0), 0)
    }
    // `x` is `m` times two to the power of `e`. 192 bits of 2 / pi are
    // enough: the ones before them give multiples of 4.
    let m = x.bitPattern & 0xFFFFFFFFFFFFF | 0x10000000000000
    let e = Int(x.bitPattern >> 52 & 0x7FF) - 1075
    let start = e > 2 ? e - 2 : 0
    let (i, n) = (start / 64, UInt64(start % 64))
    func bits(_ k: Int) -> UInt64 {
        return n == 0 ? __tsmTwoOverPi(k) : __tsmTwoOverPi(k) << n | __tsmTwoOverPi(k + 1) >> (64 - n)
    }
    let p2 = m.multipliedFullWidth(by: bits(i))
    let p1 = m.multipliedFullWidth(by: bits(i + 1))
    let p0 = m.multipliedFullWidth(by: bits(i + 2))
    let w1 = p0.high.addingReportingOverflow(p1.low)
    let c1: UInt64 = w1.overflow ? 1 : 0
    let w2 = p1.high.addingReportingOverflow(p2.low)
    let w2c = w2.partialValue.addingReportingOverflow(c1)
    let c2: UInt64 = (w2.overflow ? 1 : 0) + (w2c.overflow ? 1 : 0)
    // The product in 32 bits each, from the lowest; the point is before the
    // bit `point`.
    let words = [p0.low, w1.partialValue, w2c.partialValue, p2.high &+ c2]
    let point = 192 - (e > 2 ? 2 : e)
    let (at, by) = (point / 64, UInt64(point % 64))
    var quarter = Int(words[at] >> by & 3)
    if by == 63 && at < 3 {
        quarter = Int(words[at] >> 63 | words[at + 1] << 1 & 2)
    }
    let half = point - 1
    let more = words[half / 64] >> UInt64(half % 64) & 1 == 1
    if more {
        quarter += 1
    }
    var rest = __Wide(0, 0)
    var k = at
    while k >= 0 {
        var w = more ? ~words[k] : words[k]
        if k == at {
            w = by == 0 ? 0 : w & ((1 << by) - 1)
        }
        let high = __tsmScale(Double(w >> 32), 64 * k + 32 - point)
        let low = __tsmScale(Double(w & 0xFFFFFFFF), 64 * k - point)
        rest = __tsmAdd(rest, __tsmSum(high, low))
        k -= 1
    }
    let r = __tsmMultiply(rest, __Wide(1.5707963267948966, 6.123233995736766e-17))
    if more != (x < 0) {
        return (__Wide(-r.hi, -r.lo), x < 0 ? -quarter & 3 : quarter & 3)
    }
    return (r, x < 0 ? -quarter & 3 : quarter & 3)
}

func __tsmSin(_ r: __Wide) -> __Wide {
    let z = r.hi * r.hi
    var s = 1.0 / 355687428096000.0
    s = s * z - 1.0 / 1307674368000.0
    s = s * z + 1.0 / 6227020800.0
    s = s * z - 1.0 / 39916800.0
    s = s * z + 1.0 / 362880.0
    s = s * z - 1.0 / 5040.0
    s = s * z + 1.0 / 120.0
    s = s * z - 1.0 / 6.0
    return __tsmQuickSum(r.hi, r.hi * z * s + r.lo * (1 - z / 2))
}

func __tsmCos(_ r: __Wide) -> __Wide {
    let square = __tsmProduct(r.hi, r.hi)
    let z = square.hi
    var s = -1.0 / 6402373705728000.0
    s = s * z + 1.0 / 20922789888000.0
    s = s * z - 1.0 / 87178291200.0
    s = s * z + 1.0 / 479001600.0
    s = s * z - 1.0 / 3628800.0
    s = s * z + 1.0 / 40320.0
    s = s * z - 1.0 / 720.0
    s = s * z + 1.0 / 24.0
    let one = __tsmQuickSum(1, -z / 2)
    return __tsmQuickSum(one.hi, one.lo + (z * z * s - square.lo / 2 - r.hi * r.lo))
}

func sin(_ x: Double) -> Double {
    if x - x != 0 || x == 0 {
        return x == 0 ? x : .nan
    }
    let (r, n) = __tsmQuarter(x)
    let v = n & 1 == 0 ? __tsmSin(r).hi : __tsmCos(r).hi
    return n & 2 == 0 ? v : -v
}

func cos(_ x: Double) -> Double {
    if x - x != 0 {
        return .nan
    }
    let (r, n) = __tsmQuarter(x)
    let v = n & 1 == 0 ? __tsmCos(r).hi : __tsmSin(r).hi
    return n == 1 || n == 2 ? -v : v
}

func tan(_ x: Double) -> Double {
    if x - x != 0 || x == 0 {
        return x == 0 ? x : .nan
    }
    let (r, n) = __tsmQuarter(x)
    let (s, c) = (__tsmSin(r), __tsmCos(r))
    return n & 1 == 0 ? __tsmDivide(s, c).hi : -__tsmDivide(c, s).hi
}

// The angle whose tangent is `x`, from 0 to 1.
func __tsmAtan(_ x: __Wide) -> __Wide {
    let k = (x.hi * 8).rounded()
    let at: __Wide
    switch k {
    case 0: at = __Wide(0, 0)
    case 1: at = __Wide(0.12435499454676144, -3.1253241424539383e-18)
    case 2: at = __Wide(0.24497866312686414, 1.0698755618734451e-17)
    case 3: at = __Wide(0.35877067027057225, -2.4623815582638635e-17)
    case 4: at = __Wide(0.4636476090008061, 2.2698777452961687e-17)
    case 5: at = __Wide(0.5585993153435624, -5.4556305485916264e-18)
    case 6: at = __Wide(0.6435011087932844, 1.5834785051444286e-17)
    case 7: at = __Wide(0.7188299996216245, -2.1478388444456983e-17)
    default: at = __Wide(0.7853981633974483, 3.061616997868383e-17)
    }
    let c = k / 8
    let t = k == 0
        ? x
        : __tsmDivide(
        __tsmAdd(x, __Wide(-c, 0)), __tsmAdd(__Wide(1, 0), __tsmMultiply(x, __Wide(c, 0))))
    let z = t.hi * t.hi
    var s = -1.0 / 15.0
    s = s * z + 1.0 / 13.0
    s = s * z - 1.0 / 11.0
    s = s * z + 1.0 / 9.0
    s = s * z - 1.0 / 7.0
    s = s * z + 1.0 / 5.0
    s = s * z - 1.0 / 3.0
    let small = __tsmQuickSum(t.hi, t.hi * z * s + t.lo)
    return k == 0 ? small : __tsmAdd(at, small)
}

// The angle of the point (`x`, `y`), where neither is below zero.
func __tsmAngle(_ y: __Wide, _ x: __Wide) -> __Wide {
    if y.hi <= x.hi {
        return __tsmAtan(__tsmDivide(y, x))
    }
    let r = __tsmAtan(__tsmDivide(x, y))
    return __tsmAdd(__Wide(1.5707963267948966, 6.123233995736766e-17), __Wide(-r.hi, -r.lo))
}

func atan(_ x: Double) -> Double {
    if x != x || abs(x) < 1e-9 {
        return x
    }
    let r = abs(x) > 1e17 ? 1.5707963267948966 : __tsmAngle(__Wide(abs(x), 0), __Wide(1, 0)).hi
    return x < 0 ? -r : r
}

func atan2(_ y: Double, _ x: Double) -> Double {
    if x != x || y != y {
        return .nan
    }
    var (a, b) = (abs(y), abs(x))
    let left = x.sign == .minus
    var r = 0.0
    if a == 0 || b == .infinity && a != .infinity {
        r = left ? 3.141592653589793 : 0
    } else if b == 0 || a == .infinity && b != .infinity {
        r = 1.5707963267948966
    } else {
        if a == .infinity {
            (a, b) = (1, 1)
        }
        // (So that nothing below is too large or too small.)
        let n = max(a, b).exponent
        let ratio = a.exponent - b.exponent
        if ratio < -1000 {
            r = left ? 3.141592653589793 : a / b
        } else if ratio > 1000 {
            r = 1.5707963267948966
        } else if ratio < -60 && !left {
            r = a / b
        } else {
            let w = __tsmAngle(__Wide(__tsmScale(a, -n), 0), __Wide(__tsmScale(b, -n), 0))
            r = left ? __tsmAdd(__Wide(3.141592653589793, 1.2246467991473532e-16), __Wide(-w.hi, -w.lo)).hi : w.hi
        }
    }
    return y.sign == .minus ? -r : r
}

// The square root of 1 - x * x.
func __tsmOther(_ x: Double) -> __Wide {
    return __tsmRoot(__tsmMultiply(__tsmSum(1, -x), __tsmSum(1, x)))
}

func asin(_ x: Double) -> Double {
    let a = abs(x)
    if a > 1 || x != x || a < 1e-9 {
        return a > 1 ? .nan : x
    }
    let r = __tsmAngle(__Wide(a, 0), __tsmOther(a)).hi
    return x < 0 ? -r : r
}

func acos(_ x: Double) -> Double {
    let a = abs(x)
    if a > 1 || x != x {
        return .nan
    }
    let r = __tsmAngle(__tsmOther(a), __Wide(a, 0))
    return x < 0 ? __tsmAdd(__Wide(3.141592653589793, 1.2246467991473532e-16), __Wide(-r.hi, -r.lo)).hi : r.hi
}

// Half of e to the power of `x`, plus or minus half of its inverse.
func __tsmHalves(_ x: Double, _ sign: Double) -> __Wide {
    let (e, k) = __tsmExp(__Wide(x, 0))
    let half = __tsmScale(1, k - 1)
    let up = __Wide(e.hi * half, e.lo * half)
    if k > 60 {
        return up
    }
    let down = __tsmDivide(__Wide(0.25 * sign, 0), up)
    return __tsmAdd(up, down)
}

func __tsmSmallSinh(_ x: Double) -> Double {
    let z = x * x
    let s = ((((z / 6227020800.0 + 1.0 / 39916800.0) * z + 1.0 / 362880.0) * z + 1.0 / 5040.0) * z + 1.0 / 120.0) * z
    return x + x * z * (s + 1.0 / 6.0)
}

func sinh(_ x: Double) -> Double {
    let a = abs(x)
    if x != x || a < 0.3 {
        return x != x ? x : __tsmSmallSinh(x)
    }
    let r = a > 709 ? (a > 711 ? .infinity : __tsmScale(__tsmExp(__Wide(a, 0)).0.hi, __tsmExp(__Wide(a, 0)).1 - 1))
        : __tsmHalves(a, -1).hi
    return x < 0 ? -r : r
}

func cosh(_ x: Double) -> Double {
    let a = abs(x)
    if x != x || a > 709 {
        return a > 711 ? .infinity : x != x ? x : __tsmScale(__tsmExp(__Wide(a, 0)).0.hi, __tsmExp(__Wide(a, 0)).1 - 1)
    }
    return __tsmHalves(a, 1).hi
}

func tanh(_ x: Double) -> Double {
    let a = abs(x)
    if x != x || a < 0.3 {
        return x != x || x == 0 ? x : __tsmDivide(__Wide(__tsmSmallSinh(x), 0), __tsmHalves(a, 1)).hi
    }
    let r = a > 22 ? 1 : __tsmDivide(__tsmHalves(a, -1), __tsmHalves(a, 1)).hi
    return x < 0 ? -r : r
}

func asinh(_ x: Double) -> Double {
    let a = abs(x)
    if x != x || a < 1e-9 || a == .infinity {
        return x
    }
    var r = 0.0
    if a < 0.3 {
        let root = __tsmRoot(__tsmAdd(__tsmProduct(a, a), __Wide(1, 0)))
        r = __tsmLog1p(a + a * a / (1 + root.hi))
    } else if a > 1e9 {
        r = __tsmAdd(__tsmFullLog(a), __Wide(0.6931471805599453, 2.3190468138462996e-17)).hi
    } else {
        let root = __tsmRoot(__tsmAdd(__tsmProduct(a, a), __Wide(1, 0)))
        r = __tsmLogOf(__tsmAdd(root, __Wide(a, 0))).hi
    }
    return x < 0 ? -r : r
}

func acosh(_ x: Double) -> Double {
    if x != x || x < 1 || x == .infinity {
        return x < 1 ? .nan : x
    }
    if x > 1e9 {
        return __tsmAdd(__tsmFullLog(x), __Wide(0.6931471805599453, 2.3190468138462996e-17)).hi
    }
    let root = __tsmRoot(__tsmMultiply(__tsmSum(x, -1), __tsmSum(x, 1)))
    return __tsmLogOf(__tsmAdd(__Wide(x, 0), root)).hi
}

func atanh(_ x: Double) -> Double {
    let a = abs(x)
    if x != x || a >= 1 || a < 1e-9 {
        return a > 1 ? .nan : a == 1 ? x * .infinity : x
    }
    let q = __tsmDivide(__Wide(2 * a, 0), __tsmSum(1, -a))
    let r = __tsmLogOf(__tsmAdd(__Wide(1, 0), q)).hi / 2
    return x < 0 ? -r : r
}
#endif
