// The runtime library written in Swift. It is compiled with tinyswift
// itself (through tinyIR) and linked into every module that runs, in the
// interpreter or as WebAssembly.
//
// It may use the memory intrinsics `_tsLoad8/32/64`, `_tsStore8/32/64`,
// `_tsWrite(address, count)`, `_tsDoubleBits`/`_tsFloatBits` and
// `_tsMemorySize()`/`_tsMemoryGrow(pages)`, but no global variables.
// Memory from 8192 to 32768 is its scratch space; the heap starts at 65536.
//
// Floating-point printing: Swift prints the shortest decimal digits that
// read back as the same value (and, among those, the closest). The digits
// come from Steele & White's free-format algorithm as refined by Burger and
// Dybvig ("Printing Floating-Point Numbers Quickly and Accurately", PLDI
// 1996), using exact big-integer arithmetic.

// ---- big unsigned integers in scratch memory ------------------------------
// Layout: the limb count at `b`, then 32-bit limbs (one per 64-bit word,
// least significant first) from `b + 8`. Each number has room for 63 limbs.

func _bnR() -> Int { 8192 }
func _bnS() -> Int { 8704 }
func _bnMPlus() -> Int { 9216 }
func _bnMMinus() -> Int { 9728 }
func _bnT() -> Int { 10240 }
func _digits() -> Int { 11264 }
func _outText() -> Int { 11520 }

func _bnLen(_ b: Int) -> Int { Int(_tsLoad64(b)) }
func _bnSetLen(_ b: Int, _ n: Int) { _tsStore64(b, UInt64(n)) }
func _bnGet(_ b: Int, _ i: Int) -> UInt64 { _tsLoad64(b + 8 + 8 * i) }
func _bnPut(_ b: Int, _ i: Int, _ v: UInt64) { _tsStore64(b + 8 + 8 * i, v) }

func _bnSet(_ b: Int, _ v: UInt64) {
    _bnPut(b, 0, v & 0xFFFF_FFFF)
    _bnPut(b, 1, v >> 32)
    _bnSetLen(b, v >> 32 == 0 ? 1 : 2)
}

func _bnCopy(_ dst: Int, _ src: Int) {
    let n = _bnLen(src)
    for i in 0..<n {
        _bnPut(dst, i, _bnGet(src, i))
    }
    _bnSetLen(dst, n)
}

func _bnMulSmall(_ b: Int, _ m: UInt64) {
    var carry: UInt64 = 0
    let n = _bnLen(b)
    for i in 0..<n {
        let x = _bnGet(b, i) * m + carry
        _bnPut(b, i, x & 0xFFFF_FFFF)
        carry = x >> 32
    }
    if carry != 0 {
        _bnPut(b, n, carry)
        _bnSetLen(b, n + 1)
    }
}

/// Multiplies by 2^bits.
func _bnShl(_ b: Int, _ bits: Int) {
    var k = bits
    while k >= 31 {
        _bnMulSmall(b, 1 << 31)
        k -= 31
    }
    if k > 0 {
        _bnMulSmall(b, UInt64(1) << UInt64(k))
    }
}

/// Multiplies by 10^k.
func _bnMulPow10(_ b: Int, _ k: Int) {
    var n = k
    while n >= 9 {
        _bnMulSmall(b, 1_000_000_000)
        n -= 9
    }
    var p: UInt64 = 1
    while n > 0 {
        p *= 10
        n -= 1
    }
    if p > 1 {
        _bnMulSmall(b, p)
    }
}

func _bnCmp(_ a: Int, _ b: Int) -> Int {
    let na = _bnLen(a)
    let nb = _bnLen(b)
    if na != nb {
        return na < nb ? -1 : 1
    }
    var i = na - 1
    while i >= 0 {
        let x = _bnGet(a, i)
        let y = _bnGet(b, i)
        if x != y {
            return x < y ? -1 : 1
        }
        i -= 1
    }
    return 0
}

/// dst = a + b (`dst` may be `a`).
func _bnAdd(_ dst: Int, _ a: Int, _ b: Int) {
    let na = _bnLen(a)
    let nb = _bnLen(b)
    let n = max(na, nb)
    var carry: UInt64 = 0
    for i in 0..<n {
        let x = (i < na ? _bnGet(a, i) : 0) + (i < nb ? _bnGet(b, i) : 0) + carry
        _bnPut(dst, i, x & 0xFFFF_FFFF)
        carry = x >> 32
    }
    if carry != 0 {
        _bnPut(dst, n, carry)
        _bnSetLen(dst, n + 1)
    } else {
        _bnSetLen(dst, n)
    }
}

/// a -= b, for a >= b.
func _bnSub(_ a: Int, _ b: Int) {
    let na = _bnLen(a)
    let nb = _bnLen(b)
    var borrow: UInt64 = 0
    for i in 0..<na {
        let y = (i < nb ? _bnGet(b, i) : 0) + borrow
        let x = _bnGet(a, i)
        if x >= y {
            _bnPut(a, i, x - y)
            borrow = 0
        } else {
            _bnPut(a, i, x + 0x1_0000_0000 - y)
            borrow = 1
        }
    }
    var n = na
    while n > 1 && _bnGet(a, n - 1) == 0 {
        n -= 1
    }
    _bnSetLen(a, n)
}

// ---- shortest digits ------------------------------------------------------

/// Writes the shortest digits of f × 2^e to `_digits()` (as numbers 0...9)
/// and returns their count and the decimal exponent k, where the value is
/// 0.d1d2... × 10^k. `minExp` is the exponent of subnormals; `mantBits`
/// the number of stored fraction bits.
func _shortest(_ f: UInt64, _ e: Int, _ minExp: Int, _ mantBits: Int) -> (count: Int, k: Int) {
    let r = _bnR()
    let s = _bnS()
    let mp = _bnMPlus()
    let mm = _bnMMinus()
    let t = _bnT()
    let hidden: UInt64 = 1 << UInt64(mantBits)
    // The gap to the next value down is half as wide at a power of two.
    let unequal = f == hidden && e > minExp
    let even = f & 1 == 0
    _bnSet(r, f)
    if e >= 0 {
        _bnShl(r, unequal ? e + 2 : e + 1)
        _bnSet(s, unequal ? 4 : 2)
        _bnSet(mp, 1)
        _bnShl(mp, unequal ? e + 1 : e)
        _bnSet(mm, 1)
        _bnShl(mm, e)
    } else {
        _bnShl(r, unequal ? 2 : 1)
        _bnSet(s, 1)
        _bnShl(s, unequal ? 2 - e : 1 - e)
        _bnSet(mp, unequal ? 2 : 1)
        _bnSet(mm, 1)
    }
    // Estimate k from the binary exponent, then correct it.
    var bitLength = 0
    var x = f
    while x != 0 {
        bitLength += 1
        x >>= 1
    }
    var k = Int(Double(e + bitLength - 1) * 0.30102999566398114)
    if k >= 0 {
        _bnMulPow10(s, k)
    } else {
        _bnMulPow10(r, -k)
        _bnMulPow10(mp, -k)
        _bnMulPow10(mm, -k)
    }
    while true {
        _bnAdd(t, r, mp)
        let c = _bnCmp(t, s)
        if even ? c >= 0 : c > 0 {
            _bnMulSmall(s, 10)
            k += 1
        } else {
            break
        }
    }
    while true {
        _bnAdd(t, r, mp)
        _bnMulSmall(t, 10)
        let c = _bnCmp(t, s)
        if even ? c < 0 : c <= 0 {
            _bnMulSmall(r, 10)
            _bnMulSmall(mp, 10)
            _bnMulSmall(mm, 10)
            k -= 1
        } else {
            break
        }
    }
    var n = 0
    while true {
        _bnMulSmall(r, 10)
        _bnMulSmall(mp, 10)
        _bnMulSmall(mm, 10)
        var d = 0
        while _bnCmp(r, s) >= 0 {
            _bnSub(r, s)
            d += 1
        }
        let c1 = _bnCmp(r, mm)
        let low = even ? c1 <= 0 : c1 < 0
        _bnAdd(t, r, mp)
        let c2 = _bnCmp(t, s)
        let high = even ? c2 >= 0 : c2 > 0
        if !low && !high {
            _tsStore8(_digits() + n, UInt8(d))
            n += 1
            continue
        }
        var last = d
        if high && !low {
            last = d + 1
        } else if high && low {
            // Both neighbors are as close: take the nearer digit.
            _bnAdd(t, r, r)
            let c = _bnCmp(t, s)
            if c > 0 || (c == 0 && d % 2 == 1) {
                last = d + 1
            }
        }
        _tsStore8(_digits() + n, UInt8(last))
        n += 1
        break
    }
    return (n, k)
}

// ---- formatting -------------------------------------------------------------

func _put(_ at: Int, _ c: Int) -> Int {
    _tsStore8(at, UInt8(c))
    return at + 1
}

/// Prints a float given its fields, in Swift's `description` format.
/// `big` tells whether the value is beyond the range where every integer
/// is exact (Swift switches to exponential notation there).
/// Writes the text to `_outText()` and returns its length.
func _formatFloat(_ neg: Bool, _ exp: Int, _ frac: UInt64, _ mantBits: Int, _ bias: Int, _ maxExp: Int, _ big: Bool) -> Int {
    let start = _outText()
    var o = start
    if exp == maxExp {
        if frac != 0 {
            o = _put(o, 110)
            o = _put(o, 97)
            o = _put(o, 110)
        } else {
            if neg {
                o = _put(o, 45)
            }
            o = _put(o, 105)
            o = _put(o, 110)
            o = _put(o, 102)
        }
        return o - start
    }
    if neg {
        o = _put(o, 45)
    }
    if exp == 0 && frac == 0 {
        o = _put(o, 48)
        o = _put(o, 46)
        o = _put(o, 48)
        return o - start
    }
    let f = exp == 0 ? frac : frac | (UInt64(1) << UInt64(mantBits))
    let e = (exp == 0 ? 1 : exp) - bias
    let result = _shortest(f, e, 1 - bias, mantBits)
    let n = result.count
    let exp10 = result.k - 1
    let digits = _digits()
    if exp10 < -4 || big {
        o = _put(o, 48 + Int(_tsLoad8(digits)))
        if n > 1 {
            o = _put(o, 46)
            for i in 1..<n {
                o = _put(o, 48 + Int(_tsLoad8(digits + i)))
            }
        }
        o = _put(o, 101)
        o = _put(o, exp10 < 0 ? 45 : 43)
        let a = abs(exp10)
        if a >= 100 {
            o = _put(o, 48 + a / 100)
        }
        o = _put(o, 48 + a / 10 % 10)
        o = _put(o, 48 + a % 10)
    } else if exp10 < 0 {
        o = _put(o, 48)
        o = _put(o, 46)
        var z = -exp10 - 1
        while z > 0 {
            o = _put(o, 48)
            z -= 1
        }
        for i in 0..<n {
            o = _put(o, 48 + Int(_tsLoad8(digits + i)))
        }
    } else {
        for i in 0...exp10 {
            o = _put(o, i < n ? 48 + Int(_tsLoad8(digits + i)) : 48)
        }
        o = _put(o, 46)
        if n > exp10 + 1 {
            for i in (exp10 + 1)..<n {
                o = _put(o, 48 + Int(_tsLoad8(digits + i)))
            }
        } else {
            o = _put(o, 48)
        }
    }
    return o - start
}

func _formatDouble(_ v: Double) -> Int {
    let bits = _tsDoubleBits(v)
    let big = abs(v) > 9007199254740992.0
    return _formatFloat(bits >> 63 == 1, Int((bits >> 52) & 0x7FF), bits & 0xF_FFFF_FFFF_FFFF, 52, 1075, 2047, big)
}

func _formatFloatValue(_ v: Float) -> Int {
    let bits = UInt64(_tsFloatBits(v))
    let big = abs(v) > 16777216.0
    return _formatFloat(bits >> 31 == 1, Int((bits >> 23) & 0xFF), bits & 0x7F_FFFF, 23, 150, 255, big)
}

func _tsPrintDouble(_ v: Double) {
    _tsWrite(_outText(), _formatDouble(v))
}

func _tsPrintFloat(_ v: Float) {
    _tsWrite(_outText(), _formatFloatValue(v))
}

// ---- the heap ---------------------------------------------------------------
// A size-class allocator: blocks of up to 1024 bytes are kept, once freed,
// on one free list per multiple of 8 bytes and reused first; others come
// from a bump pointer that grows memory as needed (large blocks are not
// reused yet). Memory from the bump pointer is zero; reused blocks are
// zeroed again. State: the bump pointer at 12288, the number of live blocks
// at 12296, the free list heads from 12304.

func _heapTop() -> Int { 12288 }
func _heapLive() -> Int { 12296 }
func _freeList(_ size: Int) -> Int { 12296 + size }

func _tsAlloc(_ size: Int) -> Int {
    let n = (size + 7) / 8 * 8
    _tsStore64(_heapLive(), _tsLoad64(_heapLive()) &+ 1)
    if n <= 1024 {
        let head = Int(_tsLoad64(_freeList(n)))
        if head != 0 {
            _tsStore64(_freeList(n), _tsLoad64(head))
            var i = 0
            while i < n {
                _tsStore64(head + i, 0)
                i += 8
            }
            return head
        }
    }
    var top = Int(_tsLoad64(_heapTop()))
    if top == 0 {
        top = 65536
    }
    let end = top + n
    let have = _tsMemorySize() * 65536
    if end > have {
        if _tsMemoryGrow((end - have + 65535) / 65536) < 0 {
            fatalError("out of memory")
        }
    }
    _tsStore64(_heapTop(), UInt64(end))
    return top
}

func _tsFree(_ p: Int, _ size: Int) {
    let n = (size + 7) / 8 * 8
    _tsStore64(_heapLive(), _tsLoad64(_heapLive()) &- 1)
    if n <= 1024 {
        _tsStore64(p, _tsLoad64(_freeList(n)))
        _tsStore64(_freeList(n), UInt64(p))
    }
}

/// The number of blocks allocated and not yet freed.
func _tsLiveBlocks() -> Int { Int(_tsLoad64(_heapLive())) }

// ---- strings ----------------------------------------------------------------
// A string is null (the empty string) or an object: reference count, kind,
// byte count, capacity, then the UTF-8 bytes. Literals are objects in the
// data segment with a reference count that never reaches zero. Functions
// that take a string to append to consume it and return the result.

/// The kind of string objects (`lower::STRING_KIND`).
func _strKind() -> UInt64 { 0x7FFF_FFFF }
func _intText() -> Int { 11776 }

func _tsStrCount(_ s: Int) -> Int { s == 0 ? 0 : Int(_tsLoad64(s + 16)) }

func _copyBytes(_ dst: Int, _ src: Int, _ n: Int) {
    var i = 0
    while i + 8 <= n {
        _tsStore64(dst + i, _tsLoad64(src + i))
        i += 8
    }
    while i < n {
        _tsStore8(dst + i, _tsLoad8(src + i))
        i += 1
    }
}

/// Appends `n` bytes at `src` to `b`. A shared or full string is copied
/// first (giving up this reference to the original).
func _tsStrAppendBytes(_ b: Int, _ src: Int, _ n: Int) -> Int {
    if n == 0 {
        return b
    }
    let have = _tsStrCount(b)
    let need = have + n
    if b != 0 && _tsLoad64(b) == 1 && Int(_tsLoad64(b + 24)) >= need {
        _copyBytes(b + 32 + have, src, n)
        _tsStore64(b + 16, UInt64(need))
        return b
    }
    var cap = b == 0 ? 0 : Int(_tsLoad64(b + 24)) * 2
    if cap < need {
        cap = need
    }
    if cap < 16 {
        cap = 16
    }
    let out = _tsAlloc(32 + cap)
    _tsStore64(out, 1)
    _tsStore64(out + 8, _strKind())
    _tsStore64(out + 16, UInt64(need))
    _tsStore64(out + 24, UInt64(cap))
    if b != 0 {
        _copyBytes(out + 32, b + 32, have)
    }
    _copyBytes(out + 32 + have, src, n)
    if b != 0 {
        let rc = _tsLoad64(b)
        if rc == 1 {
            _tsFree(b, 32 + Int(_tsLoad64(b + 24)))
        } else {
            _tsStore64(b, rc - 1)
        }
    }
    return out
}

func _tsStrAppend(_ b: Int, _ s: Int) -> Int {
    s == 0 ? b : _tsStrAppendBytes(b, s + 32, _tsStrCount(s))
}

func _tsStrAppendUInt(_ b: Int, _ v: UInt64) -> Int {
    let end = _intText() + 32
    var at = end
    var x = v
    repeat {
        at -= 1
        _tsStore8(at, UInt8(48 + x % 10))
        x /= 10
    } while x != 0
    return _tsStrAppendBytes(b, at, end - at)
}

func _tsStrAppendInt(_ b: Int, _ v: Int) -> Int {
    if v >= 0 {
        return _tsStrAppendUInt(b, UInt64(v))
    }
    _tsStore8(_intText(), 45)
    let minus = _tsStrAppendBytes(b, _intText(), 1)
    return _tsStrAppendUInt(minus, UInt64(0) &- UInt64(truncatingIfNeeded: v))
}

func _tsStrAppendDouble(_ b: Int, _ v: Double) -> Int {
    _tsStrAppendBytes(b, _outText(), _formatDouble(v))
}

func _tsStrAppendFloat(_ b: Int, _ v: Float) -> Int {
    _tsStrAppendBytes(b, _outText(), _formatFloatValue(v))
}

/// The escape sequence Swift's debug description uses for byte `c` (its
/// length at `_intText()`), or 0 when the byte stands for itself.
func _escape(_ c: Int) -> Int {
    let t = _intText()
    var e = 0
    if c == 34 { e = 34 } else if c == 92 { e = 92 } else if c == 10 { e = 110 } else if c == 9 { e = 116 } else if c == 13 { e = 114 } else if c == 0 { e = 48 }
    if e != 0 {
        _tsStore8(t, 92)
        _tsStore8(t + 1, UInt8(e))
        return 2
    }
    if c < 32 || c == 127 {
        // \u{1b}
        let hex = 48
        _tsStore8(t, 92)
        _tsStore8(t + 1, 117)
        _tsStore8(t + 2, 123)
        var n = 3
        if c >= 16 {
            let d = c / 16
            _tsStore8(t + n, UInt8(d < 10 ? hex + d : 87 + d))
            n += 1
        }
        let d = c % 16
        _tsStore8(t + n, UInt8(d < 10 ? hex + d : 87 + d))
        _tsStore8(t + n + 1, 125)
        return n + 2
    }
    return 0
}

/// Appends `s` quoted and escaped, as Swift shows strings nested in
/// other values.
func _tsStrAppendEscaped(_ b: Int, _ s: Int) -> Int {
    _tsStore8(_intText() + 16, 34)
    var out = _tsStrAppendBytes(b, _intText() + 16, 1)
    let n = _tsStrCount(s)
    var start = 0
    var i = 0
    while i < n {
        let k = _escape(Int(_tsLoad8(s + 32 + i)))
        if k != 0 {
            out = _tsStrAppendBytes(out, s + 32 + start, i - start)
            _copyBytes(_intText() + 16, _intText(), k)
            out = _tsStrAppendBytes(out, _intText() + 16, k)
            start = i + 1
        }
        i += 1
    }
    if n > start {
        out = _tsStrAppendBytes(out, s + 32 + start, n - start)
    }
    _tsStore8(_intText() + 16, 34)
    return _tsStrAppendBytes(out, _intText() + 16, 1)
}

func _tsWriteString(_ s: Int) {
    if s != 0 {
        _tsWrite(s + 32, _tsStrCount(s))
    }
}

func _tsWriteEscaped(_ s: Int) {
    let e = _tsStrAppendEscaped(0, s)
    _tsWriteString(e)
    _tsFree(e, 32 + Int(_tsLoad64(e + 24)))
}

func _tsStrEq(_ a: Int, _ b: Int) -> Bool {
    let n = _tsStrCount(a)
    if n != _tsStrCount(b) {
        return false
    }
    var i = 0
    while i < n {
        if _tsLoad8(a + 32 + i) != _tsLoad8(b + 32 + i) {
            return false
        }
        i += 1
    }
    return true
}

/// Swift orders strings by their Unicode scalars, which is the order of
/// their UTF-8 bytes.
func _tsStrLess(_ a: Int, _ b: Int) -> Bool {
    let na = _tsStrCount(a)
    let nb = _tsStrCount(b)
    var i = 0
    while i < na && i < nb {
        let x = _tsLoad8(a + 32 + i)
        let y = _tsLoad8(b + 32 + i)
        if x != y {
            return x < y
        }
        i += 1
    }
    return na < nb
}
