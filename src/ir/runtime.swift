// The runtime library written in Swift. It is compiled with tinyswift
// itself (through tinyIR) and linked into every module that runs, in the
// interpreter or as WebAssembly.
//
// It may use the memory intrinsics `_tsLoad8/32/64`, `_tsStore8/32/64`,
// `_tsWrite(address, count)`, `_tsTrapWrite(address, count)`, `_tsDoubleBits`/`_tsFloatBits`/`_tsDoubleFromBits` and
// `_tsMemorySize()`/`_tsMemoryGrow(pages)`, `_tsRead(address, count)`,
// `_tsArgsSizes()`/`_tsArgsGet(address)`, `_tsFileOpen/Read/Write/Close/Remove`,
// but no global variables. `_tsThread()` is the address of the running
// thread's state (0 in programs with one thread), to which the addresses of
// scratch space and allocator state below are relative.
// The first 32 bytes stay 0: the counts of null strings and arrays. Memory
// from 8192 to 32768 is its scratch space; the heap starts at 65536.
//
// Floating-point printing: Swift prints the shortest decimal digits that
// read back as the same value (and, among those, the closest). The digits
// come from Steele & White's free-format algorithm as refined by Burger and
// Dybvig ("Printing Floating-Point Numbers Quickly and Accurately", PLDI
// 1996), using exact big-integer arithmetic.

// ---- big unsigned integers in scratch memory ------------------------------
// Layout: the limb count at `b`, then 32-bit limbs (one per 64-bit word,
// least significant first) from `b + 8`. Each number has room for 63 limbs.

func _bnR() -> Int { _tsThread() + 8192 }
func _bnS() -> Int { _tsThread() + 8704 }
func _bnMPlus() -> Int { _tsThread() + 9216 }
func _bnMMinus() -> Int { _tsThread() + 9728 }
func _bnT() -> Int { _tsThread() + 10240 }
func _digits() -> Int { _tsThread() + 11264 }
func _outText() -> Int { _tsThread() + 11520 }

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

/// b += v, for v < 2^32.
func _bnAddSmall(_ b: Int, _ v: UInt64) {
    var carry = v
    var i = 0
    let n = _bnLen(b)
    while carry != 0 && i < n {
        let x = _bnGet(b, i) + carry
        _bnPut(b, i, x & 0xFFFF_FFFF)
        carry = x >> 32
        i += 1
    }
    if carry != 0 {
        _bnPut(b, n, carry)
        _bnSetLen(b, n + 1)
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
// on one free list per multiple of 8 bytes and reused first; larger ones
// on one per size class, four to each power of two (so a block is at most
// a quarter larger than asked for). Others come from a bump pointer that
// grows memory as needed. Memory from the bump pointer is zero; reused
// blocks are zeroed again. State: the bump pointer at 12288, the number of
// live blocks at 12296, the free list heads from 12304, and those of the
// large size classes from 5632.

func _heapTop() -> Int { 12288 }
func _heapLive() -> Int { _tsThread() + 12296 }
func _freeList(_ size: Int) -> Int { _tsThread() + 12296 + size }

// In programs with several threads each thread has free lists of its own,
// and a chunk of fresh memory to carve blocks from: the next free address
// at 13368 and its end at 13376. A free list also has a count, at 14336 plus
// the block size: a list that grows long (blocks freed by a thread that
// doesn't allocate as many) gives half of its blocks to a pool all threads
// share, and an empty one is refilled from there (`crate::parallel`).
// Blocks move between threads freely: whoever frees one keeps it. Blocks of
// more than 1024 bytes are all the runtime's (`_tsHeapRefill`, `_tsHeapFree`).

func _chunk() -> Int { _tsThread() + 13368 }
func _freeCount(_ size: Int) -> Int { _tsThread() + 14336 + size }

func _allocParallel(_ n: Int) -> Int {
    if n <= 1024 {
        let list = _freeList(n)
        let head = Int(_tsLoad64(list))
        if head != 0 {
            _tsStore64(list, _tsLoad64(head))
            _tsStore64(_freeCount(n), _tsLoad64(_freeCount(n)) &- 1)
            var i = 0
            while i < n {
                _tsStore64(head + i, 0)
                i += 8
            }
            return head
        }
        let p = Int(_tsLoad64(_chunk()))
        if p + n <= Int(_tsLoad64(_chunk() + 8)) {
            _tsStore64(_chunk(), UInt64(p + n))
            return p
        }
    }
    return _tsHeapRefill(_chunk(), n)
}

func _freeParallel(_ p: Int, _ n: Int) {
    if n > 1024 {
        _tsHeapFree(_chunk(), p, n)
        return
    }
    let list = _freeList(n)
    let count = Int(_tsLoad64(_freeCount(n))) + 1
    _tsStore64(p, _tsLoad64(list))
    _tsStore64(list, UInt64(p))
    _tsStore64(_freeCount(n), UInt64(count))
    if count >= 256 {
        _tsHeapSpill(_chunk(), n)
    }
}

/// For a block of `n` bytes, more than 1024: 2^e, a quarter of the largest
/// power of two below `n`. Its class's size is the next multiple of that.
func _largeStep(_ n: Int) -> Int {
    var step = 256
    while step * 8 < n {
        step = step * 2
    }
    return step
}

/// The free list of the class of `size` bytes, 5 to 8 times `step`.
func _largeList(_ size: Int, _ step: Int) -> Int {
    var list = 5632
    var s = step
    while s > 256 {
        s = s / 2
        list += 32
    }
    return list + (size / step - 5) * 8
}

/// The size of the block for `size` bytes.
func _blockSize(_ size: Int) -> Int {
    let n = (size + 7) & -8
    return n <= 1024 ? n : _largeBlock(n)
}

func _largeBlock(_ n: Int) -> Int {
    let step = _largeStep(n)
    return (n + step - 1) / step * step
}

/// Whether memory reaches (or now reaches) up to `end`.
func _growMemory(_ end: Int) -> Bool {
    let have = _tsMemorySize() * 65536
    return end <= have || _tsMemoryGrow((end - have + 65535) / 65536) >= 0
}

func _tsAlloc(_ size: Int) -> Int {
    if _tsParallel() {
        return _allocParallel((size + 7) & -8)
    }
    let n = _blockSize(size)
    let p = _allocDirty(n)
    if p < 0 {
        // The first use of this memory: it is zero.
        return 0 &- p
    }
    var i = 0
    while i < n {
        _tsStore64(p &+ i, 0)
        i += 8
    }
    return p
}

/// `_tsAlloc`, for memory that is written right away: it isn't always zero.
func _allocBytes(_ size: Int) -> Int {
    if _tsParallel() {
        return _allocParallel((size + 7) & -8)
    }
    let p = _allocDirty(_blockSize(size))
    return p < 0 ? 0 &- p : p
}

/// A block of `n` bytes that was used before, or minus the address of a new
/// one.
func _allocDirty(_ n: Int) -> Int {
    _tsStore64(_heapLive(), _tsLoad64(_heapLive()) &+ 1)
    var list = _freeList(n)
    if n > 1024 {
        list = _largeList(n, _largeStep(n))
    }
    let head = Int(truncatingIfNeeded: _tsLoad64(list))
    if head != 0 {
        _tsStore64(list, _tsLoad64(head))
        return head
    }
    return 0 &- _allocFresh(n)
}

/// The next `n` bytes of the heap.
func _allocFresh(_ n: Int) -> Int {
    var top = Int(_tsLoad64(_heapTop()))
    if top == 0 {
        top = 65536
    }
    let end = top + n
    if !_growMemory(end) {
        fatalError("out of memory")
    }
    _tsStore64(_heapTop(), UInt64(end))
    return top
}

func _tsFree(_ p: Int, _ size: Int) {
    if _tsParallel() {
        _freeParallel(p, (size + 7) & -8)
        return
    }
    let n = _blockSize(size)
    _tsStore64(_heapLive(), _tsLoad64(_heapLive()) &- 1)
    var list = _freeList(n)
    if n > 1024 {
        list = _largeList(n, _largeStep(n))
    }
    _tsStore64(p, _tsLoad64(list))
    _tsStore64(list, UInt64(truncatingIfNeeded: p))
}

// The same for arrays, which the LLVM backend keeps apart (`memory_tag`).
func _tsAllocArray(_ size: Int) -> Int { _tsAlloc(size) }
func _tsFreeArray(_ p: Int, _ size: Int) { _tsFree(p, size) }

/// Makes the block of `old` bytes at `p` one of `new` bytes if nothing comes
/// after it, as when a program builds one large array or string: that
/// neither copies it each time nor leaves the smaller blocks behind.
func _tsExtend(_ p: Int, _ old: Int, _ new: Int) -> Bool {
    if _tsParallel() || p + _blockSize(old) != Int(_tsLoad64(_heapTop())) {
        return false
    }
    let end = p + _blockSize(new)
    if !_growMemory(end) {
        return false
    }
    _tsStore64(_heapTop(), UInt64(end))
    return true
}

// ---- destroying objects ----------------------------------------------------
// Destroying an object releases what it holds, which may destroy more. So
// that a long list doesn't need a stack as deep as it is long, objects that
// would be destroyed at a depth of more than 500 wait on a list, linked
// through their reference counts, until the outermost one is destroyed.
// Those counts stay above the ones of living objects (see `DYING` in
// ir/lower.rs).

func _waiting() -> Int { _tsThread() + 5344 }
/// Whether the objects that waited are being destroyed now.
func _destroysWaiting() -> Int { _tsThread() + 5352 }
/// The depth, for the self-hosted front end (which passes it to no function).
func _dying() -> Int { _tsThread() + 5360 }

func _tsWait(_ p: Int) {
    _tsStore64(p, _tsLoad64(_waiting()) &+ 1_099_511_627_776)
    _tsStore64(_waiting(), UInt64(p))
}

func _tsAnyWaiting() -> Bool {
    _tsLoad64(_waiting()) != 0 && _tsLoad64(_destroysWaiting()) == 0
}

/// The next object that waited, or 0.
func _tsNextWaiting() -> Int {
    let p = Int(_tsLoad64(_waiting()))
    _tsStore64(_destroysWaiting(), p == 0 ? 0 : 1)
    if p != 0 {
        _tsStore64(_waiting(), _tsLoad64(p) &- 1_099_511_627_776)
    }
    return p
}

/// Before the object `p` is destroyed: the depth for `_tsDestroyed`, or -1
/// if it has to wait.
func _tsDestroys(_ p: Int) -> Int {
    let depth = Int(_tsLoad64(_dying()))
    if depth >= 500 {
        _tsWait(p)
        return -1
    }
    _tsStore64(_dying(), UInt64(depth + 1))
    return depth
}

/// When an object has been destroyed: the next one to destroy, or 0.
func _tsDestroyed(_ depth: Int) -> Int {
    _tsStore64(_dying(), UInt64(depth))
    return depth == 0 ? _tsNextWaiting() : 0
}

/// The number of blocks allocated and not yet freed.
// ---- sorting ------------------------------------------------------------------
// A stable sort for arrays of any type. Each of its functions first takes
// what is the same in all of one sort: the size `w` of an item, a function
// that says whether the item at one address comes before the one at another
// (`$arr_less...`), and the program's comparison with its environment, which
// that function passes on. `ir::specialize` makes a version of the functions
// for every combination of these in a program, with the comparison inlined.
//
// Runs that are already in order are kept and merged. Everything else goes
// through a quicksort that moves items without branching on what it compared:
// the processor can't predict that, and a wrong guess costs more than the
// comparison. Whatever the comparison answers, the result has the same items.

/// How many items are few enough for `_sortFew`.
func _sortSmall() -> Int { 20 }

/// Sorts the `n` items at `p`.
func _tsSort(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ p: Int, _ n: Int) {
    if n < 2 {
        return
    }
    // Space to move items to, and for one more. The quicksort needs as much
    // as it sorts, but merging only half of it: what is large is sorted in
    // two halves.
    var room = 0
    if n > _sortSmall() {
        room = n * w <= 8_388_608 ? n : n - n / 2
    }
    let t = _tsAlloc(room * w + w)
    _sortItems(w, less, f, env, p, n, t, room)
    _tsFree(t, room * w + w)
}

/// Copies an item.
func _sortMove(_ w: Int, _ to: Int, _ from: Int) {
    if w == 8 {
        _tsStore64(to, _tsLoad64(from))
        return
    }
    if w == 16 {
        let a = _tsLoad64(from)
        let b = _tsLoad64(from &+ 8)
        _tsStore64(to, a)
        _tsStore64(to &+ 8, b)
        return
    }
    if w == 4 {
        _tsStore32(to, _tsLoad32(from))
        return
    }
    var i = 0
    if w < 8 {
        while i < w {
            _tsStore8(to &+ i, _tsLoad8(from &+ i))
            i = i &+ 1
        }
        return
    }
    while i < w {
        _tsStore64(to &+ i, _tsLoad64(from &+ i))
        i = i &+ 8
    }
}

/// Sorts `n` items; there is space for `room` and one more at `t`.
func _sortItems(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ p: Int, _ n: Int, _ t: Int, _ room: Int) {
    if n <= _sortSmall() {
        _sortFew(w, less, f, env, p, n, t)
        return
    }
    let run = _sortRun(w, less, f, env, p, n)
    if run == n {
        return
    }
    if run * 4 >= n {
        _sortItems(w, less, f, env, p + run * w, n - run, t, room)
        _sortMerge(w, less, f, env, p, run, n, t)
        return
    }
    if n <= room {
        var limit = 0
        while n >> limit > 0 {
            limit += 1
        }
        _sortQuick(w, less, f, env, p, n, t, limit * 2)
        return
    }
    let half = n / 2
    _sortItems(w, less, f, env, p, half, t, room)
    _sortItems(w, less, f, env, p + half * w, n - half, t, room)
    _sortMerge(w, less, f, env, p, half, n, t)
}

/// How many items from the first on are in order. If each comes before the
/// one it follows, it turns them around first.
func _sortRun(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ p: Int, _ n: Int) -> Int {
    let end = p + n * w
    var q = p + w
    if !_tsCallLess(less, f, env, q, p) {
        q = q &+ w
        while q < end && !_tsCallLess(less, f, env, q, q &- w) {
            q = q &+ w
        }
        return (q - p) / w
    }
    q = q &+ w
    while q < end && _tsCallLess(less, f, env, q, q &- w) {
        q = q &+ w
    }
    let run = (q - p) / w
    var a = p
    var b = q &- w
    while a < b {
        _sortSwap(w, a, b)
        a = a &+ w
        b = b &- w
    }
    return run
}

func _sortSwap(_ w: Int, _ a: Int, _ b: Int) {
    let step = w < 8 ? 1 : 8
    var i = 0
    while i < w {
        if step == 8 {
            let x = _tsLoad64(a &+ i)
            _tsStore64(a &+ i, _tsLoad64(b &+ i))
            _tsStore64(b &+ i, x)
        } else {
            let x = _tsLoad8(a &+ i)
            _tsStore8(a &+ i, _tsLoad8(b &+ i))
            _tsStore8(b &+ i, x)
        }
        i = i &+ step
    }
}

/// Sorts a few items by inserting one after another.
func _sortFew(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ p: Int, _ n: Int, _ t: Int) {
    let end = p + n * w
    var next = p + w
    while next < end {
        var q = next
        if _tsCallLess(less, f, env, q, q &- w) {
            _sortMove(w, t, q)
            repeat {
                _sortMove(w, q, q &- w)
                q = q &- w
            } while q > p && _tsCallLess(less, f, env, t, q &- w)
            _sortMove(w, q, t)
        }
        next = next &+ w
    }
}

/// Merges the first `m` items with those after them, up to the `n`th.
func _sortMerge(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ p: Int, _ m: Int, _ n: Int, _ t: Int) {
    let middle = p + m * w
    let end = p + n * w
    if !_tsCallLess(less, f, env, middle, middle - w) {
        return
    }
    if m <= n - m {
        // The first items make place, and it fills up from the start.
        _tsCopyBytes(t, p, m * w)
        let stop = t + m * w
        var a = t
        var b = middle
        var to = p
        while a < stop && b < end {
            let second = _tsCallLess(less, f, env, b, a)
            _sortMove(w, to, second ? b : a)
            let step = second ? w : 0
            b = b &+ step
            a = a &+ (w &- step)
            to = to &+ w
        }
        _tsCopyBytes(to, a, stop - a)
        return
    }
    // The last ones do, and it fills up from the end.
    _tsCopyBytes(t, middle, (n - m) * w)
    var a = middle - w
    var b = t + (n - m - 1) * w
    var to = end - w
    while a >= p && b >= t {
        let first = _tsCallLess(less, f, env, b, a)
        _sortMove(w, to, first ? a : b)
        let step = first ? w : 0
        a = a &- step
        b = b &- (w &- step)
        to = to &- w
    }
    _tsCopyBytes(p, t, b + w - t)
}

/// Sorts `n` items, with space for one more at `t`. After `limit` bad
/// choices of what to split them at, it merges instead.
func _sortQuick(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ first: Int, _ count: Int, _ t: Int, _ limit: Int) {
    var p = first
    var n = count
    var left = limit
    while n > _sortSmall() {
        if left == 0 {
            let half = n / 2
            _sortQuick(w, less, f, env, p, half, t, 0)
            _sortQuick(w, less, f, env, p + half * w, n - half, t, 0)
            _sortMerge(w, less, f, env, p, half, n, t)
            return
        }
        left -= 1
        let end = p + n * w
        let pivot = t + n * w
        let eighth = n / 8
        _sortMove(w, pivot, _sortMedian(w, less, f, env, p, p + eighth * 4 * w, p + eighth * 7 * w, eighth))
        // Those before the pivot stay, the others go to `t`: each item is
        // written to both places, and only one of them moves on.
        var a = p
        var b = t
        var q = p
        while q < end {
            let before = _tsCallLess(less, f, env, q, pivot)
            _sortMove(w, a, q)
            _sortMove(w, b, q)
            let step = before ? w : 0
            a = a &+ step
            b = b &+ (w &- step)
            q = q &+ w
        }
        _tsCopyBytes(a, t, b - t)
        if a > p {
            let before = (a - p) / w
            _sortQuick(w, less, f, env, p, before, t, left)
            p = a
            n -= before
            continue
        }
        // Nothing comes before the pivot: whatever equals it is in place.
        b = t
        q = p
        while q < end {
            let after = _tsCallLess(less, f, env, pivot, q)
            _sortMove(w, a, q)
            _sortMove(w, b, q)
            let step = after ? 0 : w
            a = a &+ step
            b = b &+ (w &- step)
            q = q &+ w
        }
        _tsCopyBytes(a, t, b - t)
        n -= (a - p) / w
        p = a
    }
    _sortFew(w, less, f, env, p, n, t)
}

/// The address of about the median of the items around three addresses:
/// `n` items follow each.
func _sortMedian(_ w: Int, _ less: Int, _ f: Int, _ env: Int, _ x: Int, _ y: Int, _ z: Int, _ n: Int) -> Int {
    var a = x
    var b = y
    var c = z
    if n >= 8 {
        let m = n / 8
        a = _sortMedian(w, less, f, env, a, a + m * 4 * w, a + m * 7 * w, m)
        b = _sortMedian(w, less, f, env, b, b + m * 4 * w, b + m * 7 * w, m)
        c = _sortMedian(w, less, f, env, c, c + m * 4 * w, c + m * 7 * w, m)
    }
    let ab = _tsCallLess(less, f, env, a, b)
    if ab != _tsCallLess(less, f, env, a, c) {
        return a
    }
    return _tsCallLess(less, f, env, b, c) == ab ? b : c
}

// ---- exclusive access -------------------------------------------------------
// The accesses to variables in progress (`sema/exclusivity.rs`), innermost
// first, as blocks of three words: the next one, what identifies the
// variable, and whether the access changes it.

func _accesses() -> Int { _tsThread() + 5136 }

/// Whether no access in progress rules out this one.
func _tsAccessOK(_ id: Int, _ write: Bool) -> Bool {
    var a = Int(_tsLoad64(_accesses()))
    while a != 0 {
        if Int(truncatingIfNeeded: _tsLoad64(a + 8)) == id && (write || _tsLoad64(a + 16) != 0) {
            return false
        }
        a = Int(_tsLoad64(a))
    }
    return true
}

func _tsAccessBegin(_ id: Int, _ write: Bool) -> Bool {
    if !_tsAccessOK(id, write) {
        return false
    }
    let a = _tsAlloc(24)
    _tsStore64(a, _tsLoad64(_accesses()))
    _tsStore64(a + 8, UInt64(truncatingIfNeeded: id))
    _tsStore64(a + 16, write ? 1 : 0)
    _tsStore64(_accesses(), UInt64(a))
    return true
}

func _tsAccessEnd() {
    let a = Int(_tsLoad64(_accesses()))
    _tsStore64(_accesses(), _tsLoad64(a))
    _tsFree(a, 24)
}

/// Notes an access that lasts until `_tsAccessDrop` is given the result;
/// 0 if another in progress rules it out.
func _tsAccessHold(_ id: Int, _ write: Bool) -> Int {
    return _tsAccessBegin(id, write) ? Int(_tsLoad64(_accesses())) : 0
}

/// Ends the access `a` (0 for none), which others may have followed.
func _tsAccessDrop(_ a: Int) -> Int {
    if a != 0 {
        var link = _accesses()
        while Int(_tsLoad64(link)) != a {
            link = Int(_tsLoad64(link))
        }
        _tsStore64(link, _tsLoad64(a))
        _tsFree(a, 24)
    }
    return 0
}

func _tsLiveBlocks() -> Int { Int(_tsLoad64(_heapLive())) }

// ---- strings ----------------------------------------------------------------
// A string is null (the empty string) or an object: reference count, kind,
// byte count, capacity, then the UTF-8 bytes. Literals are objects in the
// data segment with a reference count that never reaches zero. Functions
// that take a string to append to consume it and return the result.

/// The kind of string objects (`lower::STRING_KIND`).
func _strKind() -> UInt64 { 0x7FFF_FFFF }
func _intText() -> Int { _tsThread() + 11776 }

// (The null string's count is 0 as well: the first 32 bytes of memory are.)
func _tsStrCount(_ s: Int) -> Int { Int(truncatingIfNeeded: _tsLoad64(s &+ 16)) }

/// Copies `n` bytes.
func _tsCopyBytes(_ dst: Int, _ src: Int, _ n: Int) {
    var i = 0
    while i &+ 8 <= n {
        _tsStore64(dst &+ i, _tsLoad64(src &+ i))
        i = i &+ 8
    }
    while i < n {
        _tsStore8(dst &+ i, _tsLoad8(src &+ i))
        i = i &+ 1
    }
}

// Text is searched and compared 8 bytes at a time. `_ones` has a 1 in every
// byte and `_highs` the highest bit of every byte.
func _ones() -> UInt64 { 0x0101_0101_0101_0101 }
func _highs() -> UInt64 { 0x8080_8080_8080_8080 }

/// The highest bit of the first byte of `w` that is 0. (Later bytes may
/// have theirs too.)
func _zeroBytes(_ w: UInt64) -> UInt64 { (w &- _ones()) & (w ^ 0xFFFF_FFFF_FFFF_FFFF) & _highs() }

/// Which byte the lowest bit of `m` is in; each byte has its highest bit or
/// none.
func _firstByte(_ m: UInt64) -> Int {
    let lowest = (m & (0 &- m)) >> 7
    return Int(truncatingIfNeeded: (lowest &* 0x0001_0203_0405_0607) >> 56)
}

/// The address of the first byte `b` from `p` on, or `end`.
func _findByte(_ p: Int, _ end: Int, _ b: UInt8) -> Int {
    let all = UInt64(b) &* _ones()
    var at = p
    while at &+ 8 <= end {
        let found = _zeroBytes(_tsLoad64(at) ^ all)
        if found != 0 {
            return at &+ _firstByte(found)
        }
        at = at &+ 8
    }
    while at < end && _tsLoad8(at) != b {
        at = at &+ 1
    }
    return at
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
        _tsCopyBytes(b + 32 + have, src, n)
        _tsStore64(b + 16, UInt64(need))
        return b
    }
    // Only a full string grows (a shared one is copied as large as it is).
    var cap = b == 0 ? 0 : Int(_tsLoad64(b + 24))
    if cap < need {
        cap = max(cap * 2, need)
    }
    if cap < 16 {
        cap = 16
    }
    if b != 0 && _tsLoad64(b) == 1 && _tsExtend(b, 32 + Int(_tsLoad64(b + 24)), 32 + cap) {
        _tsCopyBytes(b + 32 + have, src, n)
        _tsStore64(b + 16, UInt64(need))
        _tsStore64(b + 24, UInt64(cap))
        return b
    }
    let out = _allocBytes(32 + cap)
    _tsStore64(out, 1)
    _tsStore64(out + 8, _strKind())
    _tsStore64(out + 16, UInt64(need))
    _tsStore64(out + 24, UInt64(cap))
    if b != 0 {
        _tsCopyBytes(out + 32, b + 32, have)
    }
    _tsCopyBytes(out + 32 + have, src, n)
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

func _tsStrAppendByte(_ b: Int, _ v: UInt8) -> Int {
    _tsStore8(_intText(), v)
    return _tsStrAppendBytes(b, _intText(), 1)
}

/// The length of the well-formed UTF-8 sequence at `p` (`end` the end of
/// the text), or minus the length of the maximal ill-formed subpart there
/// (Unicode 3.9: Swift replaces each with one U+FFFD).
func _utf8Valid(_ p: Int, _ end: Int) -> Int {
    let c = _tsLoad8(p)
    if c < 0x80 {
        return 1
    }
    var lo: UInt8 = 0x80
    var hi: UInt8 = 0xBF
    var n = 0
    if c >= 0xC2 && c <= 0xDF {
        n = 2
    } else if c >= 0xE0 && c <= 0xEF {
        n = 3
        if c == 0xE0 {
            lo = 0xA0
        }
        if c == 0xED {
            hi = 0x9F
        }
    } else if c >= 0xF0 && c <= 0xF4 {
        n = 4
        if c == 0xF0 {
            lo = 0x90
        }
        if c == 0xF4 {
            hi = 0x8F
        }
    } else {
        return -1
    }
    var i = 1
    while i < n {
        if p + i >= end {
            return -i
        }
        let b = _tsLoad8(p + i)
        if b < lo || b > hi {
            return -i
        }
        lo = 0x80
        hi = 0xBF
        i += 1
    }
    return n
}

/// `s` (consumed) with each ill-formed UTF-8 subpart replaced by U+FFFD.
func _tsStrRepairUTF8(_ s: Int) -> Int {
    let base = s + 32
    let end = base + _tsStrCount(s)
    var p = base
    while p < end {
        let k = _utf8Valid(p, end)
        if k < 0 {
            break
        }
        p += k
    }
    if p >= end {
        return s
    }
    var out = 0
    p = base
    while p < end {
        let k = _utf8Valid(p, end)
        if k > 0 {
            out = _tsStrAppendBytes(out, p, k)
            p += k
        } else {
            _tsStore8(_intText(), 0xEF)
            _tsStore8(_intText() + 1, 0xBF)
            _tsStore8(_intText() + 2, 0xBD)
            out = _tsStrAppendBytes(out, _intText(), 3)
            p -= k
        }
    }
    // `s` was built for this call: its only reference.
    _tsFree(s, 32 + Int(_tsLoad64(s + 24)))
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
    if c == 34 || c == 39 { e = c } else if c == 92 { e = 92 } else if c == 10 { e = 110 } else if c == 9 { e = 116 } else if c == 13 { e = 114 } else if c == 0 { e = 48 }
    if e != 0 {
        _tsStore8(t, 92)
        _tsStore8(t + 1, UInt8(e))
        return 2
    }
    if c < 32 || c == 127 {
        // \u{1B}
        _tsStore8(t, 92)
        _tsStore8(t + 1, 117)
        _tsStore8(t + 2, 123)
        let low = c % 16
        _tsStore8(t + 3, UInt8(48 + c / 16))
        _tsStore8(t + 4, UInt8(low < 10 ? 48 + low : 55 + low))
        _tsStore8(t + 5, 125)
        return 6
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
            _tsCopyBytes(_intText() + 16, _intText(), k)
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

/// Writes `s` as `_tsStrAppendEscaped` shows it, without using the heap.
func _tsWriteEscaped(_ s: Int) {
    _tsStore8(_intText(), 34)
    _tsWrite(_intText(), 1)
    let n = _tsStrCount(s)
    var start = 0
    var i = 0
    while i < n {
        let k = _escape(Int(_tsLoad8(s + 32 + i)))
        if k != 0 {
            _tsWrite(s + 32 + start, i - start)
            _tsWrite(_intText(), k)
            start = i + 1
        }
        i += 1
    }
    _tsWrite(s + 32 + start, n - start)
    _tsStore8(_intText(), 34)
    _tsWrite(_intText(), 1)
}

/// Where the texts at `a` and `b` differ in their first `n` bytes, or `n`.
func _firstDifference(_ a: Int, _ b: Int, _ n: Int) -> Int {
    var i = 0
    while i &+ 8 <= n && _tsLoad64(a &+ i) == _tsLoad64(b &+ i) {
        i = i &+ 8
    }
    while i < n && _tsLoad8(a &+ i) == _tsLoad8(b &+ i) {
        i = i &+ 1
    }
    return i
}

/// Strings are equal, and in order, by their scalars in NFC. ASCII ends what
/// is before it, and nothing before it changes it.
func _tsStrEq(_ a: Int, _ b: Int) -> Bool {
    return a == b || _sameText(a &+ 32, _tsStrCount(a), b &+ 32, _tsStrCount(b))
}

func _sameText(_ a: Int, _ na: Int, _ b: Int, _ nb: Int) -> Bool {
    let i = _firstDifference(a, b, min(na, nb))
    if i == na && i == nb {
        return true
    }
    if (i < na && _tsLoad8(a &+ i) >= 0x80) || (i < nb && _tsLoad8(b &+ i) >= 0x80) {
        return _compareTexts(a, na, b, nb, i) == 0
    }
    return false
}

func _tsStrLess(_ a: Int, _ b: Int) -> Bool {
    let na = _tsStrCount(a)
    let nb = _tsStrCount(b)
    let p = a &+ 32
    let q = b &+ 32
    let i = _firstDifference(p, q, min(na, nb))
    let x = i < na ? Int(_tsLoad8(p &+ i)) : -1
    let y = i < nb ? Int(_tsLoad8(q &+ i)) : -1
    if x >= 0x80 || y >= 0x80 || (i &+ 1 < na && _tsLoad8(p &+ i &+ 1) >= 0xCC)
        || (i &+ 1 < nb && _tsLoad8(q &+ i &+ 1) >= 0xCC) {
        return _compareTexts(p, na, q, nb, i) < 0
    }
    return x < y
}

// ---- strings that are equal but encoded differently ---------------------------
// Canonical equivalence (UAX #15). The table of what NFC may change
// (`rt::normal_table`) is at 98304, in programs that compare strings, laid
// out like the grapheme table. After its 8192 bytes come the scalars that
// stand for others, one word each: the scalar, then one or two others from
// bits 21 and 42, and at the top whether NFC keeps the others.

func _normalTable() -> Int { 98304 }
func _decompositions() -> Int { 106496 }

/// 0 for a scalar that stays as it is in NFC, whatever is before it and
/// unless something joins it: else its combining class, or 255.
func _unsettled(_ cp: Int) -> Int {
    if cp >= 0x3040 && cp < 0x3100 {
        return cp == 0x3099 || cp == 0x309A ? 8 : 0
    }
    if cp < 0x300 || (cp >= 0x3400 && cp < 0xA000) || (cp >= 0xAC00 && cp <= 0xD7A3) {
        return 0
    }
    return _rangeLookup(_normalTable(), cp)
}

func _combining(_ cp: Int) -> Int {
    let v = _unsettled(cp)
    return v == 255 ? 0 : v
}

/// Adds the scalars that `cp` stands for to the words at `buf`, of which
/// there are `n`.
func _decompose(_ cp: Int, _ buf: Int, _ n: Int) -> Int {
    if cp >= 0xAC00 && cp <= 0xD7A3 {
        let s = cp - 0xAC00
        _tsStore64(buf + n * 8, UInt64(0x1100 + s / 588))
        _tsStore64(buf + n * 8 + 8, UInt64(0x1161 + s % 588 / 28))
        if s % 28 == 0 {
            return n + 2
        }
        _tsStore64(buf + n * 8 + 16, UInt64(0x11A7 + s % 28))
        return n + 3
    }
    var lo = 0
    var hi = cp < 0xC0 ? -1 : Int(_tsLoad64(_decompositions())) - 1
    while lo <= hi {
        let mid = (lo + hi) / 2
        let w = _tsLoad64(_decompositions() + 8 + mid * 8)
        let c = Int(w & 0x1F_FFFF)
        if c < cp {
            lo = mid + 1
        } else if c > cp {
            hi = mid - 1
        } else {
            let k = _decompose(Int((w >> 21) & 0x1F_FFFF), buf, n)
            let b = Int((w >> 42) & 0x1F_FFFF)
            return b == 0 ? k : _decompose(b, buf, k)
        }
    }
    _tsStore64(buf + n * 8, UInt64(cp))
    return n + 1
}

/// The scalar for `a` followed by `b`, or 0.
func _compose(_ a: Int, _ b: Int) -> Int {
    if a >= 0x1100 && a < 0x1113 && b >= 0x1161 && b < 0x1176 {
        return 0xAC00 + ((a - 0x1100) * 21 + b - 0x1161) * 28
    }
    if a >= 0xAC00 && a <= 0xD7A3 && (a - 0xAC00) % 28 == 0 && b > 0x11A7 && b < 0x11C3 {
        return a + b - 0x11A7
    }
    let w = UInt64(a | b << 21)
    let n = Int(_tsLoad64(_decompositions()))
    var i = 1
    while i <= n {
        let x = _tsLoad64(_decompositions() &+ i &* 8)
        if x >> 21 == w {
            return Int(x & 0x1F_FFFF)
        }
        i = i &+ 1
    }
    return 0
}

/// Starts reading the text from `p` to `end` in NFC: the state of
/// `_nfcNext`, which is `p`, `end`, the count of scalars that wait at 32, and
/// how many of them were read.
func _nfcStart(_ which: Int, _ p: Int, _ end: Int) -> Int {
    // (Where numbers are printed, too, but never at the same time.)
    let s = _tsThread() + 9984 + 640 * which
    _tsStore64(s, UInt64(p))
    _tsStore64(s + 8, UInt64(end))
    _tsStore64(s + 16, 0)
    _tsStore64(s + 24, 0)
    return s
}

/// The next scalar, or -1. (In a run of more than 60 scalars that combine,
/// only neighbors do.)
func _nfcNext(_ s: Int) -> Int {
    let k = Int(_tsLoad64(s + 24))
    if k < Int(_tsLoad64(s + 16)) {
        _tsStore64(s + 24, UInt64(k + 1))
        return Int(_tsLoad64(s + 32 + k * 8))
    }
    let p = Int(_tsLoad64(s))
    let end = Int(_tsLoad64(s + 8))
    if p >= end {
        return -1
    }
    let (first, second) = _utf8Next(p, end)
    if _unsettled(first) == 0 && _settledAt(second, end) {
        _tsStore64(s, UInt64(second))
        return first
    }
    let buf = s + 32
    var n = _decompose(first, buf, 0)
    var at = second
    while at < end && n < 60 && !_settledAt(at, end) {
        let (c, next) = _utf8Next(at, end)
        n = _decompose(c, buf, n)
        at = next
    }
    _tsStore64(s, UInt64(at))
    var i = 1
    while i < n {
        let c = _tsLoad64(buf + i * 8)
        let cc = _combining(Int(c))
        var k = i
        while cc != 0 && k > 0 && _combining(Int(_tsLoad64(buf + k * 8 - 8))) > cc {
            _tsStore64(buf + k * 8, _tsLoad64(buf + k * 8 - 8))
            k -= 1
        }
        _tsStore64(buf + k * 8, c)
        i += 1
    }
    var start = -1
    var w = 0
    var last = 0
    i = 0
    while i < n {
        let c = Int(_tsLoad64(buf + i * 8))
        let cc = _combining(c)
        i += 1
        if start >= 0 && (w - 1 == start || (last != 0 && last < cc)) {
            let made = _compose(Int(_tsLoad64(buf + start * 8)), c)
            if made != 0 {
                _tsStore64(buf + start * 8, UInt64(made))
                continue
            }
        }
        if cc == 0 {
            start = w
        }
        last = cc
        _tsStore64(buf + w * 8, UInt64(c))
        w += 1
    }
    _tsStore64(s + 16, UInt64(w))
    _tsStore64(s + 24, 1)
    return Int(_tsLoad64(buf))
}

/// Whether the text ends at `p`, or has a scalar there that stays as it is.
func _settledAt(_ p: Int, _ end: Int) -> Bool {
    if p >= end {
        return true
    }
    // (From E4 to E9 are Chinese characters.)
    let b = _tsLoad8(p)
    if b < 0xCC || (b >= 0xE4 && b <= 0xE9) {
        return true
    }
    let (c, _) = _utf8Next(p, end)
    return _unsettled(c) == 0
}

func _insideScalar(_ p: Int, _ end: Int) -> Bool {
    return p < end && _tsLoad8(p) & 0xC0 == 0x80
}

/// -1, 0 or 1: compares two texts in NFC. They first differ at byte `from`,
/// or one ends.
func _compareTexts(_ a: Int, _ na: Int, _ b: Int, _ nb: Int, _ from: Int) -> Int {
    var i = from
    while i > 0 && (_insideScalar(a + i, a + na) || _insideScalar(b + i, b + nb)) {
        i -= 1
    }
    let (x, p) = i < na ? _utf8Next(a + i, a + na) : (-1, a + na)
    let (y, q) = i < nb ? _utf8Next(b + i, b + nb) : (-1, b + nb)
    if _unsettled(x) == 0 && _unsettled(y) == 0 && _settledAt(p, a + na) && _settledAt(q, b + nb) {
        return x < y ? -1 : x > y ? 1 : 0
    }
    // From the last scalar that nothing before it can join.
    while i > 0 {
        i -= 1
        while i > 0 && _insideScalar(a + i, a + na) {
            i -= 1
        }
        if _settledAt(a + i, a + na) {
            break
        }
    }
    let s = _nfcStart(0, a + i, a + na)
    let t = _nfcStart(1, b + i, b + nb)
    while true {
        let x = _nfcNext(s)
        let y = _nfcNext(t)
        if x != y {
            return x < y ? -1 : 1
        }
        if x < 0 {
            return 0
        }
    }
}

/// Whether the text of the string `s` is in NFC as it is.
func _isNFC(_ s: Int) -> Bool {
    let end = s + 32 + _tsStrCount(s)
    var p = s + 32
    while p < end {
        if _tsLoad8(p) < 0xCC {
            p = p &+ 1
        } else {
            let (c, next) = _utf8Next(p, end)
            if _unsettled(c) != 0 {
                return false
            }
            p = next
        }
    }
    return true
}

// ---- grapheme clusters ------------------------------------------------------
// Swift's `Character` is an extended grapheme cluster (UAX #29). The
// Grapheme_Cluster_Break table (`rt::grapheme_table`) is at 16384: its
// length, then one word per range: first scalar, last scalar << 21, and
// the break value << 42 (Extended_Pictographic is its 0x80 bit).

func _gcbTable() -> Int { 16384 }

/// The Grapheme_Cluster_Break value of scalar `cp`.
func _gcb(_ cp: Int) -> Int {
    if cp >= 0xAC00 && cp <= 0xD7A3 {
        return (cp - 0xAC00) % 28 == 0 ? 12 : 13
    }
    return _rangeLookup(_gcbTable(), cp)
}

/// The value of the range holding `cp` in a range table laid out like
/// the grapheme table, or 0.
func _rangeLookup(_ table: Int, _ cp: Int) -> Int {
    var lo = 0
    var hi = Int(_tsLoad64(table)) - 1
    while lo <= hi {
        let mid = (lo + hi) / 2
        let w = Int(_tsLoad64(table + 8 + mid * 8))
        let first = w & 0x1F_FFFF
        let last = (w >> 21) & 0x1F_FFFF
        if last < cp {
            lo = mid + 1
        } else if first > cp {
            hi = mid - 1
        } else {
            return w >> 42
        }
    }
    return 0
}

/// Decodes the UTF-8 scalar at `p` (with `end` the end of the text):
/// the scalar and the address after it.
func _utf8Next(_ p: Int, _ end: Int) -> (Int, Int) {
    let c = Int(_tsLoad8(p))
    var n = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4
    if p + n > end {
        n = 1
    }
    if n == 1 {
        return (c, p + 1)
    }
    let b1 = Int(_tsLoad8(p + 1)) & 0x3F
    if n == 2 {
        return (((c & 0x1F) << 6) | b1, p + 2)
    }
    let b2 = Int(_tsLoad8(p + 2)) & 0x3F
    if n == 3 {
        return (((c & 0x0F) << 12) | (b1 << 6) | b2, p + 3)
    }
    let b3 = Int(_tsLoad8(p + 3)) & 0x3F
    return (((c & 0x07) << 18) | (b1 << 12) | (b2 << 6) | b3, p + 4)
}

/// Whether there is a grapheme cluster boundary between break values
/// `prev` and `next`.
func _gcBreak(_ prev: Int, _ next: Int, _ riOdd: Bool, _ pictZwj: Bool, _ linked: Bool) -> Bool {
    let p = prev & 0x7F
    let n = next & 0x7F
    if p == 1 && n == 2 { return false }
    if p == 1 || p == 2 || p == 3 || n == 1 || n == 2 || n == 3 { return true }
    if p == 9 && (n == 9 || n == 10 || n == 12 || n == 13) { return false }
    if (p == 12 || p == 10) && (n == 10 || n == 11) { return false }
    if (p == 13 || p == 11) && n == 11 { return false }
    if n == 4 || n == 5 || n == 8 || n >= 15 || p == 7 { return false }
    if p == 5 && pictZwj && (next & 0x80) != 0 { return false }
    if n == 14 && linked { return false }
    if p == 6 && n == 6 { return !riOdd }
    return true
}

/// Whether an Indic consonant and its extenders end with break value `g`:
/// 1, or 2 with a linker among them, which joins the next consonant. `indic`
/// is the answer before `g`.
func _gcIndic(_ indic: Int, _ g: Int) -> Int {
    if g == 14 { return 1 }
    if g == 15 && indic > 0 { return 2 }
    return g == 4 || g == 5 ? indic : 0
}

/// The end (byte offset) of the grapheme cluster of string `s` that
/// starts at byte offset `i`.
func _tsGraphemeEnd(_ s: Int, _ i: Int) -> Int {
    let base = s + 32
    let end = base + _tsStrCount(s)
    var at = base + i
    let c = Int(_tsLoad8(at))
    // Fast path: an ASCII character other than CR, followed by ASCII.
    if c < 0x80 && c != 13 && (at + 1 >= end || _tsLoad8(at + 1) < 0x80) {
        return i + 1
    }
    let (cp, next) = _utf8Next(at, end)
    var prev = _gcb(cp)
    at = next
    var ri = (prev & 0x7F) == 6 ? 1 : 0
    var inPict = (prev & 0x80) != 0
    var pictZwj = false
    var indic = _gcIndic(0, prev)
    while at < end {
        let (cp2, after) = _utf8Next(at, end)
        let g = _gcb(cp2)
        if _gcBreak(prev, g, ri % 2 == 1, pictZwj, indic == 2) {
            break
        }
        pictZwj = inPict && (g & 0x7F) == 5
        inPict = (g & 0x80) != 0 || (inPict && (g == 4 || g >= 15 && g <= 16))
        indic = _gcIndic(indic, g)
        ri = (g & 0x7F) == 6 ? ri + 1 : 0
        prev = g
        at = after
    }
    return at - base
}

/// The number of grapheme clusters in `s` (Swift's `String.count`).
func _tsCharCount(_ s: Int) -> Int {
    let n = _tsStrCount(s)
    var i = 0
    var k = 0
    while i < n {
        i = _tsGraphemeEnd(s, i)
        k += 1
    }
    return k
}

/// The byte at offset `i` of `s`, which has one there.
func _tsStrByteAt(_ s: Int, _ i: Int) -> UInt8 { _tsLoad8(s + 32 + i) }

/// The start (byte offset) of the scalar that has the byte at offset `i`
/// of `s`, or `i` at the end.
func _tsScalarStart(_ s: Int, _ i: Int) -> Int {
    if i >= _tsStrCount(s) {
        return i
    }
    var at = i
    while at > 0 && _tsLoad8(s + 32 + at) & 0xC0 == 0x80 {
        at -= 1
    }
    return at
}

/// The start (byte offset) of the grapheme cluster of `s` that ends at byte
/// offset `end` (more than 0).
func _tsGraphemeStart(_ s: Int, _ end: Int) -> Int {
    let base = s + 32
    let stop = base + _tsStrCount(s)
    // Back to a place that starts a cluster whatever is before it. Then
    // forward, a cluster at a time.
    var i = _tsScalarStart(s, end - 1)
    var next = _gcb(_utf8Next(base + i, stop).0)
    while i > 0 {
        let before = _tsScalarStart(s, i - 1)
        let g = _gcb(_utf8Next(base + before, stop).0)
        if _gcBreak(g, next, true, g == 5, g == 4 || g == 5 || g == 15) {
            break
        }
        i = before
        next = g
    }
    while true {
        let after = _tsGraphemeEnd(s, i)
        if after >= end {
            return i
        }
        i = after
    }
}

/// The start (byte offset) of the last grapheme cluster of the non-empty
/// string `s`.
func _tsLastGrapheme(_ s: Int) -> Int {
    _tsGraphemeStart(s, _tsStrCount(s))
}

/// The grapheme cluster of `s` that starts at byte offset `i`.
func _tsCharacterAt(_ s: Int, _ i: Int) -> Int {
    _tsSubstring(s, i, _tsGraphemeEnd(s, i))
}

/// Moves the last characters of `s`, which `new` was just appended to and
/// nothing else holds, to byte offset `i`: `new` is written there after
/// the bytes from there on have moved up.
func _tsStrMoveEnd(_ s: Int, _ i: Int, _ new: Int) {
    let n = _tsStrCount(new)
    let from = s + 32 + i
    let to = from + n
    var left = _tsStrCount(s) - n - i
    while left >= 8 {
        left = left &- 8
        _tsStore64(to &+ left, _tsLoad64(from &+ left))
    }
    while left > 0 {
        left = left &- 1
        _tsStore8(to &+ left, _tsLoad8(from &+ left))
    }
    _tsCopyBytes(from, new + 32, n)
}

/// A new string holding bytes `i..<j` of `s`.
func _tsSubstring(_ s: Int, _ i: Int, _ j: Int) -> Int {
    _tsStrAppendBytes(0, s + 32 + i, j - i)
}

// ---- string methods -----------------------------------------------------------

/// Whether bytes `n` bytes at `a` and at `b` are equal.
func _bytesEqual(_ a: Int, _ b: Int, _ n: Int) -> Bool {
    var i = 0
    while i &+ 8 <= n {
        if _tsLoad64(a &+ i) != _tsLoad64(b &+ i) {
            return false
        }
        i = i &+ 8
    }
    while i < n {
        if _tsLoad8(a &+ i) != _tsLoad8(b &+ i) {
            return false
        }
        i = i &+ 1
    }
    return true
}

func _tsStrContains(_ s: Int, _ x: Int) -> Bool {
    let n = _tsStrCount(s)
    let m = _tsStrCount(x)
    if m == 0 {
        return true
    }
    var i = 0
    while i + m <= n {
        if _bytesEqual(s + 32 + i, x + 32, m) && _betweenChars(s, i) && _betweenChars(s, i + m) {
            return true
        }
        i += 1
    }
    if _isNFC(s) && _isNFC(x) {
        return false
    }
    i = 0
    while i < n {
        if _charsMatch(s, i, x) {
            return true
        }
        i = _tsGraphemeEnd(s, i)
    }
    return false
}

/// Whether a character of `s` ends at byte `i`, which may be amid one only
/// where a scalar outside of ASCII is around.
func _betweenChars(_ s: Int, _ i: Int) -> Bool {
    if i == 0 || i >= _tsStrCount(s) {
        return true
    }
    if _tsLoad8(s + 32 + i) < 0x80 && _tsLoad8(s + 31 + i) < 0x80 {
        return true
    }
    return _tsGraphemeEnd(s, _tsGraphemeStart(s, i)) == i
}

/// Whether the characters of `s` from byte `from` on start with those of `x`.
func _charsMatch(_ s: Int, _ from: Int, _ x: Int) -> Bool {
    let n = _tsStrCount(s)
    let m = _tsStrCount(x)
    var j = from
    var k = 0
    while j < n && k < m {
        let jj = _tsGraphemeEnd(s, j)
        let kk = _tsGraphemeEnd(x, k)
        if !_sameText(s + 32 + j, jj - j, x + 32 + k, kk - k) {
            return false
        }
        j = jj
        k = kk
    }
    return k == m
}

func _tsStrHasPrefix(_ s: Int, _ x: Int) -> Bool {
    let n = _tsStrCount(s)
    let m = _tsStrCount(x)
    let i = _firstDifference(s + 32, x + 32, min(n, m))
    if i == m {
        return _betweenChars(s, i)
    }
    if (i >= n || _tsLoad8(s + 32 + i) < 0x80) && _tsLoad8(x + 32 + i) < 0x80 {
        return false
    }
    return _charsMatch(s, 0, x)
}

func _tsStrHasSuffix(_ s: Int, _ x: Int) -> Bool {
    var j = _tsStrCount(s)
    var k = _tsStrCount(x)
    while j > 0 && k > 0 && _tsLoad8(s + 31 + j) == _tsLoad8(x + 31 + k) {
        j -= 1
        k -= 1
    }
    if k == 0 {
        return _betweenChars(s, j)
    }
    if (j == 0 || _tsLoad8(s + 31 + j) < 0x80) && _tsLoad8(x + 31 + k) < 0x80 {
        return false
    }
    j = _tsStrCount(s)
    k = _tsStrCount(x)
    while j > 0 && k > 0 {
        let jj = _tsGraphemeStart(s, j)
        let kk = _tsGraphemeStart(x, k)
        if !_sameText(s + 32 + jj, j - jj, x + 32 + kk, k - kk) {
            return false
        }
        j = jj
        k = kk
    }
    return k == 0
}

/// A copy of `s` with ASCII letters in upper or lower case.
func _tsStrMapCase(_ s: Int, _ upper: Bool) -> Int {
    let n = _tsStrCount(s)
    if n == 0 {
        return 0
    }
    let r = _tsStrAppendBytes(0, s + 32, n)
    var i = 0
    while i < n {
        let c = _tsLoad8(r + 32 + i)
        if upper && c >= 97 && c <= 122 {
            _tsStore8(r + 32 + i, c - 32)
        } else if !upper && c >= 65 && c <= 90 {
            _tsStore8(r + 32 + i, c + 32)
        }
        i += 1
    }
    return r
}

/// `String(repeating: s, count: n)`.
func _tsStrRepeat(_ s: Int, _ n: Int) -> Int {
    if n < 0 {
        fatalError("Negative count not allowed")
    }
    var r = 0
    var i = 0
    while i < n {
        r = _tsStrAppend(r, s)
        i += 1
    }
    return r
}

/// Finds the next piece of `s` for `split(separator: sep)`, starting at
/// byte offset `start`: where the piece ends (at the next separator
/// character, or the end) and where the next piece starts (past that
/// separator, or past the end).
func _tsNextPiece(_ s: Int, _ start: Int, _ sep: Int) -> (Int, Int) {
    let n = _tsStrCount(s)
    let m = _tsStrCount(sep)
    var i = start
    let c = _tsLoad8(sep + 32)
    if m == 1 && c != 10 && c != 13 {
        // A byte of ASCII is a character unless a line break or the byte
        // after it says otherwise.
        let base = s &+ 32
        let all = UInt64(c) &* _ones()
        while i &+ 8 < n {
            let w = _tsLoad64(base &+ i)
            let found = _zeroBytes(w ^ all) | (w & _highs())
            if found == 0 {
                // The last of these may go on.
                i = i &+ 7
                continue
            }
            let k = _firstByte(found)
            let isSeparator = _tsLoad8(base &+ i &+ k) == c
            if isSeparator {
                i = i &+ k
            } else if k > 0 {
                i = i &+ k &- 1
            }
            let next = _tsGraphemeEnd(s, i)
            if isSeparator && next == i &+ 1 {
                return (i, next)
            }
            i = next
        }
    }
    while i < n {
        let j = _tsGraphemeEnd(s, i)
        if _sameText(s + 32 + i, j - i, sep + 32, m) {
            return (i, j)
        }
        i = j
    }
    return (n, n + 1)
}

/// Where the next character `c` of `s` starts, from byte offset `start` on;
/// the end of `s` if there is none.
func _tsFindCharacter(_ s: Int, _ start: Int, _ c: Int) -> Int {
    let (at, _) = _tsNextPiece(s, start, c)
    return at
}

// ---- hashing ------------------------------------------------------------------
// Dictionary keys hash with SplitMix64's finalizer over the value's bits, or
// over a string's bytes folded into a word. (Dictionaries keep the order of
// insertion, so programs don't notice what the hashes are.)

func _tsMix(_ v: Int) -> Int {
    var x = UInt64(truncatingIfNeeded: v) &+ 0x9E37_79B9_7F4A_7C15
    x = (x ^ (x >> 30)) &* 0xBF58_476D_1CE4_E5B9
    x = (x ^ (x >> 27)) &* 0x94D0_49BB_1331_11EB
    return Int(truncatingIfNeeded: x ^ (x >> 31))
}

func _tsStrHash(_ s: Int) -> Int {
    let n = _tsStrCount(s)
    let (h, plain) = _hashText(s &+ 32, n)
    return plain || _isNFC(s) ? h : _hashNormal(s &+ 32, n)
}

/// The hash of the bytes of a text, and whether they are all ASCII.
func _hashText(_ p: Int, _ n: Int) -> (Int, Bool) {
    var h = UInt64(truncatingIfNeeded: n)
    var all: UInt64 = 0
    var i = 0
    while i &+ 8 <= n {
        let x = _tsLoad64(p &+ i)
        all = all | x
        h = (h ^ x) &* 0x9E37_79B9_7F4A_7C15
        h = h ^ (h >> 32)
        i = i &+ 8
    }
    var rest: UInt64 = 0
    while i < n {
        rest = rest << 8 | UInt64(_tsLoad8(p &+ i))
        i = i &+ 1
    }
    let plain = (all | rest) & 0x8080_8080_8080_8080 == 0
    return (_tsMix(Int(truncatingIfNeeded: (h ^ rest) &* 0x9E37_79B9_7F4A_7C15)), plain)
}

/// The hash of a text that is not in NFC: that of the same in NFC.
func _hashNormal(_ p: Int, _ n: Int) -> Int {
    let s = _nfcStart(0, p, p + n)
    var size = 0
    while true {
        let c = _nfcNext(s)
        if c < 0 {
            break
        }
        size += c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4
    }
    _ = _nfcStart(0, p, p + n)
    // As `_hashText` does it, from words of 8 bytes and what is left.
    var h = UInt64(size)
    var word: UInt64 = 0
    var k = 0
    while true {
        let c = _nfcNext(s)
        if c < 0 {
            break
        }
        var more = c < 0x80 ? 0 : c < 0x800 ? 1 : c < 0x10000 ? 2 : 3
        var byte = more == 0 ? c : ((0xF00 >> (more + 1)) & 0xFF) | c >> (6 * more)
        while true {
            word = word | UInt64(byte) << UInt64(8 * k)
            k += 1
            if k == 8 {
                h = (h ^ word) &* 0x9E37_79B9_7F4A_7C15
                h = h ^ (h >> 32)
                word = 0
                k = 0
            }
            if more == 0 {
                break
            }
            more -= 1
            byte = 0x80 | ((c >> (6 * more)) & 0x3F)
        }
    }
    var rest: UInt64 = 0
    while k > 0 {
        k -= 1
        rest = rest << 8 | (word & 0xFF)
        word = word >> 8
    }
    return _tsMix(Int(truncatingIfNeeded: (h ^ rest) &* 0x9E37_79B9_7F4A_7C15))
}

/// Folds hash `x` into `h` (for structs, field by field).
func _tsHashCombine(_ h: Int, _ x: Int) -> Int {
    _tsMix(h &* 31 &+ x)
}

// ---- Character properties and number parsing ----------------------------------

/// The character property table (`rt::props_table`) is at 65536, below the
/// heap, in programs that use it. Same layout as the grapheme table.
func _propsTable() -> Int { 65536 }

/// Properties of Character `c` (from its first scalar): 1 letter, 2 number,
/// 4 uppercase, 8 lowercase, 16 punctuation, 32 whitespace, 64 newline.
func _tsCharProps(_ c: Int) -> Int {
    let base = c + 32
    let (cp, _) = _utf8Next(base, base + _tsStrCount(c))
    var p = 0
    if (cp >= 0x09 && cp <= 0x0D) || cp == 0x20 || cp == 0x85 || cp == 0xA0 || cp == 0x1680
        || (cp >= 0x2000 && cp <= 0x200A) || cp == 0x2028 || cp == 0x2029 || cp == 0x202F
        || cp == 0x205F || cp == 0x3000 {
        p = 32
    }
    if (cp >= 10 && cp <= 13) || cp == 0x85 || cp == 0x2028 || cp == 0x2029 {
        p |= 64
    }
    if cp >= 0x80 {
        return p | _rangeLookup(_propsTable(), cp)
    }
    let lower = cp | 32
    if lower >= 97 && lower <= 122 {
        return cp <= 90 ? 1 | 4 : 1 | 8
    }
    if cp >= 48 && cp <= 57 {
        return 2
    }
    if (cp >= 0x21 && cp <= 0x2F && cp != 36 && cp != 43) || (cp >= 0x3A && cp <= 0x40 && cp != 60 && cp != 61 && cp != 62)
        || (cp >= 0x5B && cp <= 0x60 && cp != 94 && cp != 96) || cp == 123 || cp == 125 {
        return 16
    }
    return p
}

/// The ASCII value of Character `c` (a CR LF pair counts as 10), or -1.
func _tsCharAscii(_ c: Int) -> Int {
    let n = _tsStrCount(c)
    let b = Int(_tsLoad8(c + 32))
    if n == 1 && b < 0x80 {
        return b
    }
    if n == 2 && b == 13 {
        return 10
    }
    return -1
}

/// Parses all of `s` as a decimal integer in `lo...hi`: whether it is
/// one, and its value.
func _tsParseInt(_ s: Int, _ lo: Int, _ hi: Int) -> (Bool, Int) {
    let n = _tsStrCount(s)
    var i = 0
    var neg = false
    if n > 0 {
        let c = _tsLoad8(s + 32)
        if c == 43 || c == 45 {
            neg = c == 45
            i = 1
        }
    }
    if i == n {
        return (false, 0)
    }
    // Accumulate negatively, so that Int.min fits.
    var v = 0
    while i < n {
        let d = Int(_tsLoad8(s + 32 + i)) - 48
        if d < 0 || d > 9 {
            return (false, 0)
        }
        // 18 digits always fit.
        if i >= 18 && v < (Int.min + d) / 10 {
            return (false, 0)
        }
        v = v &* 10 &- d
        i = i &+ 1
    }
    if !neg {
        if v == Int.min {
            return (false, 0)
        }
        v = -v
    }
    if v < lo || v > hi {
        return (false, 0)
    }
    return (true, v)
}

/// Parses all of `s` as an unsigned decimal integer no larger than `hi`
/// (compared as unsigned).
func _tsParseUInt(_ s: Int, _ hi: UInt64) -> (Bool, UInt64) {
    let n = _tsStrCount(s)
    var i = 0
    if n > 0 && _tsLoad8(s + 32) == 43 {
        i = 1
    }
    if i == n {
        return (false, 0)
    }
    var v: UInt64 = 0
    while i < n {
        let d = Int(_tsLoad8(s + 32 + i)) - 48
        if d < 0 || d > 9 {
            return (false, 0)
        }
        let dd = UInt64(d)
        // 19 digits always fit.
        if i >= 19 && v > (UInt64.max - dd) / 10 {
            return (false, 0)
        }
        v = v &* 10 &+ dd
        i = i &+ 1
    }
    if v > hi {
        return (false, 0)
    }
    return (true, v)
}

/// Positive infinity.
func _inf() -> Double {
    let zero = 0.0
    return 1.0 / zero
}

/// `10^e` for `0 <= e <= 22` (exact).
func _pow10(_ e: Int) -> Double {
    var r = 1.0
    var k = 0
    while k < e {
        r *= 10.0
        k += 1
    }
    return r
}

/// The number of significant bits of big integer `b`.
func _bnBitLen(_ b: Int) -> Int {
    var n = _bnLen(b)
    while n > 1 && _bnGet(b, n - 1) == 0 {
        n -= 1
    }
    var top = _bnGet(b, n - 1)
    var bits = 32 * (n - 1)
    while top != 0 {
        bits += 1
        top >>= 1
    }
    return bits
}

/// Bit `i` of big integer `b`.
func _bnBit(_ b: Int, _ i: Int) -> UInt64 {
    let limb = i / 32
    if limb >= _bnLen(b) {
        return 0
    }
    return (_bnGet(b, limb) >> UInt64(i % 32)) & 1
}

/// Divides by 2, dropping the low bit.
func _bnShr1(_ b: Int) {
    let n = _bnLen(b)
    for i in 0..<n {
        let hi: UInt64 = i + 1 < n ? (_bnGet(b, i + 1) & 1) << 31 : 0
        _bnPut(b, i, (_bnGet(b, i) >> 1) | hi)
    }
    if n > 1 && _bnGet(b, n - 1) == 0 {
        _bnSetLen(b, n - 1)
    }
}

/// The double nearest to q × 2^e (q != 0), rounding ties to even; `sticky`
/// says that the exact value is a little more than that.
func _makeDouble(_ q0: UInt64, _ e: Int, _ sticky: Bool) -> Double {
    var q = q0
    var b = e
    while q < UInt64(1) << 63 {
        q <<= 1
        b -= 1
    }
    var e2 = b + 63
    if e2 > 1023 {
        return _inf()
    }
    var keep = 53
    if e2 < -1022 {
        keep = 53 - (-1022 - e2)
    }
    if keep < 0 {
        return 0
    }
    let drop = 64 - keep
    var mant: UInt64 = drop == 64 ? 0 : q >> UInt64(drop)
    let rem: UInt64 = drop == 64 ? q : q & ((UInt64(1) << UInt64(drop)) - 1)
    let half = UInt64(1) << UInt64(drop - 1)
    if rem > half || (rem == half && (sticky || mant & 1 == 1)) {
        mant += 1
    }
    if keep < 53 {
        // Subnormal (or rounded up to the smallest normal number).
        return _tsDoubleFromBits(mant)
    }
    if mant == UInt64(1) << 53 {
        mant >>= 1
        e2 += 1
        if e2 > 1023 {
            return _inf()
        }
    }
    return _tsDoubleFromBits(UInt64(e2 + 1023) << 52 | (mant & ((UInt64(1) << 52) - 1)))
}

/// The double nearest to R × 10^e, for the big integer R in `_bnR()`.
func _bigToDouble(_ e: Int, _ sticky0: Bool) -> Double {
    let r = _bnR()
    var sticky = sticky0
    if e >= 0 {
        _bnMulPow10(r, e)
        let bits = _bnBitLen(r)
        if bits <= 64 {
            let hi: UInt64 = _bnLen(r) > 1 ? _bnGet(r, 1) << 32 : 0
            return _makeDouble(_bnGet(r, 0) | hi, 0, sticky)
        }
        var q: UInt64 = 0
        var i = bits - 1
        while i >= bits - 64 {
            q = q << 1 | _bnBit(r, i)
            i -= 1
        }
        while i >= 0 && !sticky {
            sticky = _bnBit(r, i) != 0
            i -= 1
        }
        return _makeDouble(q, bits - 64, sticky)
    }
    // R / 10^-e: scale R so that the quotient has 63 or 64 bits, then
    // divide bit by bit.
    let d = _bnS()
    _bnSet(d, 1)
    _bnMulPow10(d, -e)
    let k = _bnBitLen(d) - _bnBitLen(r) + 63
    if k > 0 {
        _bnShl(r, k)
    } else if k < 0 {
        _bnShl(d, -k)
    }
    let t = _bnT()
    _bnCopy(t, d)
    _bnShl(t, 63)
    var q: UInt64 = 0
    for _ in 0..<64 {
        q <<= 1
        if _bnCmp(r, t) >= 0 {
            _bnSub(r, t)
            q |= 1
        }
        _bnShr1(t)
    }
    if _bnBitLen(r) != 0 {
        sticky = true
    }
    return _makeDouble(q, -k, sticky)
}

/// Whether the `n` bytes at `p` spell `word` (its bytes packed little
/// endian, lowercase), ignoring ASCII case.
func _wordIs(_ p: Int, _ n: Int, _ word: Int, _ len: Int) -> Bool {
    if n != len {
        return false
    }
    var i = 0
    while i < n {
        if (Int(_tsLoad8(p + i)) | 32) != (word >> (8 * i)) & 0xFF {
            return false
        }
        i += 1
    }
    return true
}

/// Parses the bytes from `start` to `end`, which follow `0x`: `1.8p3`.
func _parseHexDouble(_ start: Int, _ end: Int) -> (Bool, Double) {
    var at = start
    var bits: UInt64 = 0
    var exp = 0
    var seen = false
    var dot = false
    var sticky = false
    while at < end {
        let c = Int(_tsLoad8(at))
        let low = c | 32
        var d = -1
        if c >= 48 && c <= 57 {
            d = c - 48
        } else if low >= 97 && low <= 102 {
            d = low - 87
        }
        if c == 46 && !dot {
            dot = true
        } else if d >= 0 {
            seen = true
            if bits < 0x0100_0000_0000_0000 {
                bits = bits * 16 + UInt64(d)
                if dot {
                    exp -= 4
                }
            } else {
                if d != 0 {
                    sticky = true
                }
                if !dot {
                    exp += 4
                }
            }
        } else {
            break
        }
        at += 1
    }
    if !seen {
        return (false, 0)
    }
    if at < end && (Int(_tsLoad8(at)) | 32) == 112 {
        at += 1
        var eneg = false
        if at < end && (_tsLoad8(at) == 43 || _tsLoad8(at) == 45) {
            eneg = _tsLoad8(at) == 45
            at += 1
        }
        if at == end {
            return (false, 0)
        }
        var e = 0
        while at < end {
            let d = Int(_tsLoad8(at)) - 48
            if d < 0 || d > 9 {
                return (false, 0)
            }
            if e < 100000 {
                e = e * 10 + d
            }
            at += 1
        }
        exp += eneg ? -e : e
    }
    if at != end {
        return (false, 0)
    }
    return (true, bits == 0 ? 0 : _makeDouble(bits, exp, sticky))
}

/// Parses all of `s` as a floating-point number (`1`, `-2.5`, `1e10`, `.5`,
/// `0x1.8p3`, `inf`, `nan`). Correctly rounded, using big integers beyond the exact fast path.
func _tsParseDouble(_ s: Int) -> (Bool, Double) {
    let n = _tsStrCount(s)
    let p = s + 32
    var i = 0
    var neg = false
    if n > 0 && (_tsLoad8(p) == 43 || _tsLoad8(p) == 45) {
        neg = _tsLoad8(p) == 45
        i = 1
    }
    if _wordIs(p + i, n - i, 0x666e69, 3) || _wordIs(p + i, n - i, 0x7974696e69666e69, 8) {
        return (true, neg ? -_inf() : _inf())
    }
    if _wordIs(p + i, n - i, 0x6e616e, 3) {
        return (true, _inf() - _inf())
    }
    if i + 2 < n && _tsLoad8(p + i) == 48 && (Int(_tsLoad8(p + i + 1)) | 32) == 120 {
        let (good, v) = _parseHexDouble(p + i + 2, p + n)
        return (good, neg ? -v : v)
    }
    // The significant digits (at most 120 of them) go into a big
    // integer; the value is that times 10^exp, plus a bit if `sticky`.
    _bnSet(_bnR(), 0)
    var digits = 0
    var exp = 0
    var seen = false
    var dot = false
    var sticky = false
    while i < n {
        let c = Int(_tsLoad8(p + i))
        if c == 46 && !dot {
            dot = true
        } else if c >= 48 && c <= 57 {
            seen = true
            if digits < 120 {
                if digits > 0 || c != 48 {
                    digits += 1
                    _bnMulSmall(_bnR(), 10)
                    _bnAddSmall(_bnR(), UInt64(c - 48))
                }
                if dot {
                    exp -= 1
                }
            } else {
                if c != 48 {
                    sticky = true
                }
                if !dot {
                    exp += 1
                }
            }
        } else {
            break
        }
        i += 1
    }
    if !seen {
        return (false, 0)
    }
    if i < n && (Int(_tsLoad8(p + i)) | 32) == 101 {
        i += 1
        var eneg = false
        if i < n && (_tsLoad8(p + i) == 43 || _tsLoad8(p + i) == 45) {
            eneg = _tsLoad8(p + i) == 45
            i += 1
        }
        if i == n {
            return (false, 0)
        }
        var e = 0
        while i < n {
            let d = Int(_tsLoad8(p + i)) - 48
            if d < 0 || d > 9 {
                return (false, 0)
            }
            if e < 100000 {
                e = e * 10 + d
            }
            i += 1
        }
        exp += eneg ? -e : e
    }
    if i != n {
        return (false, 0)
    }
    var v = 0.0
    if digits == 0 || digits - 1 + exp < -325 {
        v = 0
    } else if digits - 1 + exp > 309 {
        v = _inf()
    } else if digits <= 15 && exp >= -22 && exp <= 22 && !sticky {
        // Exact digits and power of ten: one correctly rounded operation.
        let hi: UInt64 = _bnLen(_bnR()) > 1 ? _bnGet(_bnR(), 1) << 32 : 0
        let m = Double(_bnGet(_bnR(), 0) | hi)
        v = exp >= 0 ? m * _pow10(exp) : m / _pow10(-exp)
    } else {
        v = _bigToDouble(exp, sticky)
    }
    return (true, neg ? -v : v)
}

// ---- tasks ------------------------------------------------------------------
// The scheduler for targets where a program cannot switch stacks (the
// interpreter and WebAssembly), with the functions of `crate::coro`. There a
// task suspends by returning: every function it is in saves its state and
// returns, up to `_coEnter`, and to go on they are all called again and jump
// to where they were (`ir/suspend.rs` makes them do so). The mode says
// which: 0 running, 1 being suspended, 2 being resumed.
//
// A task is a block of eight words: the next one in its queue, the object it
// is parked on, whether it is parked, its function and argument, and its
// saved state (address, capacity and size). Code outside any task never
// suspends: it runs the others while it waits. It has such a block too.

func _coMode() -> Int { 5152 }
/// The end of the state saved so far by the running task.
func _coEnd() -> Int { 5160 }
/// The running task, or 0 before there was any.
func _coRunning() -> Int { 5168 }
/// The ready queue: its first task and its last one.
func _coHead() -> Int { 5176 }
func _coTail() -> Int { 5184 }
/// How many mutexes are held (tasks started meanwhile have to wait).
func _coHeld() -> Int { 5192 }
/// Sleeping tasks: a binary heap (the first to wake on top) of three words
/// each, the time, a number that keeps their order, and the task. Its
/// address, its size, its capacity and the next number.
func _coTimers() -> Int { 5200 }
func _coTimerCount() -> Int { 5208 }
func _coTimerRoom() -> Int { 5216 }
func _coTimerNumber() -> Int { 5224 }
/// The lists of parked tasks: 256 pairs of words, by a hash of the object.
func _coParked() -> Int { 5232 }
/// The block of the code outside any task.
func _coTop() -> Int { 5248 }
/// The host's pollables that tasks wait for: pairs of words, a pollable and
/// its task. Their address, their number and the room for them in bytes.
func _coPolls() -> Int { 5312 }
func _coPollCount() -> Int { 5320 }
func _coPollRoom() -> Int { 5328 }
/// Counts the tasks run while there are any.
func _coTurn() -> Int { 5336 }

func _word(_ at: Int) -> Int { Int(truncatingIfNeeded: _tsLoad64(at)) }
func _setWord(_ at: Int, _ v: Int) { _tsStore64(at, UInt64(truncatingIfNeeded: v)) }

func _coCurrent() -> Int {
    let co = _word(_coRunning())
    return co == 0 ? _coTop() : co
}

/// Frees memory from `_allocState`.
func _freeState(_ p: Int, _ size: Int) {
    _setWord(_heapLive(), _word(_heapLive()) &+ 1)
    _tsFree(p, size)
}

/// Memory twice as large (or more, for `need` bytes) with what is in `p`.
func _growState(_ p: Int, _ used: Int, _ room: Int, _ need: Int) -> Int {
    let new = _allocState(need)
    var i = 0
    while i < used {
        _tsStore64(new + i, _tsLoad64(p + i))
        i += 8
    }
    if room > 0 {
        _freeState(p, room)
    }
    return new
}

/// Room for `size` bytes of the state of a function that is being suspended.
func _tsCoSave(_ size: Int) -> Int {
    let co = _coCurrent()
    let base = _word(co + 40)
    let room = _word(co + 48)
    let used = _word(_coEnd()) - base
    if used + size <= room {
        _setWord(_coEnd(), base + used + size)
        return base + used
    }
    let more = max(256, room * 2, used + size)
    let new = _growState(base, used, room, more)
    _setWord(co + 40, new)
    _setWord(co + 48, more)
    _setWord(_coEnd(), new + used + size)
    return new + used
}

/// Makes a task ready to run. The code outside any task isn't queued: it
/// runs the scheduler and looks at its flag.
func _coPush(_ co: Int) {
    _setWord(co + 16, 0)
    if co == _coTop() {
        return
    }
    _setWord(co, 0)
    if _word(_coHead()) == 0 {
        _setWord(_coHead(), co)
    } else {
        _setWord(_word(_coTail()), co)
    }
    _setWord(_coTail(), co)
}

/// Runs a task until it finishes or suspends.
func _coEnter(_ co: Int) {
    let before = _word(_coRunning())
    _setWord(_coRunning(), co)
    let used = _word(co + 56)
    if used > 0 {
        _setWord(_coEnd(), _word(co + 40) + used)
        _setWord(_coMode(), 2)
    }
    _tsCallTask(_word(co + 24), _word(co + 32))
    _setWord(_coRunning(), before)
    if _word(_coMode()) == 1 {
        _setWord(_coMode(), 0)
        _setWord(co + 56, _word(_coEnd()) - _word(co + 40))
        return
    }
    if _word(co + 48) > 0 {
        _freeState(_word(co + 40), _word(co + 48))
    }
    _freeState(co, 64)
}

/// Starts a task, which runs when the caller suspends or finishes.
func _tsCoSpawn(_ function: Int, _ argument: Int, _ parallel: Bool, _ busy: Int) {
    let co = _allocState(64)
    _setWord(co + 24, function)
    _setWord(co + 32, argument)
    _coPush(co)
}

func _tsCoHold(_ lock: Int) { _setWord(_coHeld(), _word(_coHeld()) + 1) }
func _tsCoUnhold(_ lock: Int) { _setWord(_coHeld(), _word(_coHeld()) - 1) }

func _coBefore(_ a: Int, _ b: Int) -> Bool {
    let x = _word(a)
    let y = _word(b)
    return x != y ? x < y : _word(a + 8) < _word(b + 8)
}

func _coCopyTimer(_ from: Int, _ to: Int) {
    _setWord(to, _word(from))
    _setWord(to + 8, _word(from + 8))
    _setWord(to + 16, _word(from + 16))
}

func _coAddTimer(_ time: Int, _ co: Int) {
    let n = _word(_coTimerCount())
    let room = _word(_coTimerRoom())
    // One place more than there are timers, to move them through.
    if (n + 2) * 24 > room {
        let more = max(384, room * 2)
        _setWord(_coTimers(), _growState(_word(_coTimers()), n * 24, room, more))
        _setWord(_coTimerRoom(), more)
    }
    let heap = _word(_coTimers())
    let new = heap + (n + 1) * 24
    let number = _word(_coTimerNumber())
    _setWord(_coTimerNumber(), number + 1)
    _setWord(new, time)
    _setWord(new + 8, number)
    _setWord(new + 16, co)
    var i = n
    while i > 0 && _coBefore(new, heap + (i - 1) / 2 * 24) {
        _coCopyTimer(heap + (i - 1) / 2 * 24, heap + i * 24)
        i = (i - 1) / 2
    }
    _coCopyTimer(new, heap + i * 24)
    _setWord(_coTimerCount(), n + 1)
}

/// Takes the timer at place `at` of the heap away.
func _coDropTimer(_ at: Int) {
    let heap = _word(_coTimers())
    let n = _word(_coTimerCount()) - 1
    _setWord(_coTimerCount(), n)
    if at == n {
        return
    }
    let last = heap + n * 24
    var i = at
    while 2 * i + 1 < n {
        var k = 2 * i + 1
        if k + 1 < n && _coBefore(heap + (k + 1) * 24, heap + k * 24) {
            k += 1
        }
        if !_coBefore(heap + k * 24, last) {
            break
        }
        _coCopyTimer(heap + k * 24, heap + i * 24)
        i = k
    }
    while i > 0 && _coBefore(last, heap + (i - 1) / 2 * 24) {
        _coCopyTimer(heap + (i - 1) / 2 * 24, heap + i * 24)
        i = (i - 1) / 2
    }
    _coCopyTimer(last, heap + i * 24)
}

/// Wakes the sleepers whose time has come. Returns when the next one's
/// comes, or 0 without any.
func _coFireTimers() -> Int {
    if _word(_coTimerCount()) == 0 {
        return 0
    }
    let heap = _word(_coTimers())
    let now = __tsMonotonicNanos()
    while _word(_coTimerCount()) > 0 && _word(heap) <= now {
        let co = _word(heap + 16)
        _coDropTimer(0)
        // One that is parked on an object may have been woken already.
        if _word(co + 16) == 2 {
            _coUnpark(co)
        }
        if _word(co + 16) != 0 {
            _coPush(co)
        }
    }
    return _word(_coTimerCount()) == 0 ? 0 : _word(heap)
}

/// Takes a parked task off the list of its object.
func _coUnpark(_ co: Int) {
    let list = _coBucket(_word(co + 8))
    var before = 0
    var c = _word(list)
    while c != co {
        before = c
        c = _word(c)
    }
    let next = _word(co)
    if before == 0 {
        _setWord(list, next)
    } else {
        _setWord(before, next)
    }
    if next == 0 {
        _setWord(list + 8, before)
    }
}

/// Outside any task: runs the next ready task or, if `block`, waits for a
/// sleeper or a pollable. False when there is nothing to run or wait for.
func _coRunNext(_ block: Bool) -> Bool {
    let next = _coFireTimers()
    if block && _word(_coTop() + 16) == 0 {
        return true
    }
    let polls = _word(_coPollCount())
    let co = _word(_coHead())
    if co != 0 {
        _setWord(_coHead(), _word(co))
        _coEnter(co)
        // With tasks ready, look at the pollables only now and then.
        if polls > 0 {
            _setWord(_coTurn(), _word(_coTurn()) &+ 1)
            if _word(_coTurn()) % 32 == 0 {
                ts_host_wait(-1)
            }
        }
        return true
    }
    if next == 0 && polls == 0 {
        return false
    }
    if block {
        ts_host_wait(next)
    } else if polls > 0 {
        ts_host_wait(-1)
    }
    return true
}

// Waiting for the host, until a time (0: for as long as it takes, -1: only
// to look at the pollables). `ts_host_wait` stands for the function below
// that the target has (see `Host` in `ir/suspend.rs`).
@_extern(c) func ts_host_wait(_ until: Int)

/// The interpreter: its limit on the steps of a program covers waiting too.
func _tsWaitSpinning(_ until: Int) {
    while __tsMonotonicNanos() < until {}
}

@_extern(wasm, module: "wasi_snapshot_preview1", name: "poll_oneoff")
func _wasiPollOneoff(_ subscriptions: Int32, _ events: Int32, _ count: Int32, _ happened: Int32) -> Int32

/// WASI preview 1.
func _tsWaitPreview1(_ until: Int) {
    let left = until - __tsMonotonicNanos()
    if left <= 0 {
        return
    }
    // A subscription (48 bytes) to the monotonic clock, 1, for the time from
    // now at 24; an event (32 bytes); and the number of events. The memory
    // is zero.
    let p = _tsAlloc(88)
    _tsStore32(p + 16, 1)
    _setWord(p + 24, left)
    let at = Int32(truncatingIfNeeded: p)
    if _wasiPollOneoff(at, at + 48, 1, at + 80) != 0 {
        while __tsMonotonicNanos() < until {}
    }
    _tsFree(p, 88)
}

@_extern(wasm, module: "wasi:clocks/monotonic-clock@0.2.0", name: "subscribe-duration")
func _wasiSubscribe(_ nanoseconds: Int) -> Int32
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[method]pollable.block")
func _wasiBlock(_ pollable: Int32)
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "[resource-drop]pollable")
func _wasiDrop(_ pollable: Int32)
@_extern(wasm, module: "wasi:io/poll@0.2.0", name: "poll")
func _wasiPoll(_ list: Int32, _ count: Int32, _ result: Int32)

/// WASI 0.2, in programs that never wait for a pollable.
func _tsWaitPreview2(_ until: Int) {
    let left = until - __tsMonotonicNanos()
    if left > 0 {
        let timer = _wasiSubscribe(left)
        _wasiBlock(timer)
        _wasiDrop(timer)
    }
}

/// WASI 0.2: also makes the tasks ready whose pollables are.
func _tsWaitPolling(_ until: Int) {
    let n = _word(_coPollCount())
    let polls = _word(_coPolls())
    // The result (an address and a count), then the list of handles, with a
    // timer last if there is a limit.
    let size = 8 + 4 * (n + 1)
    let p = _tsAlloc(size)
    var i = 0
    while i < n {
        _tsStore32(p + 8 + 4 * i, UInt32(truncatingIfNeeded: _word(polls + 16 * i)))
        i += 1
    }
    var timer: Int32 = 0
    if until != 0 {
        timer = _wasiSubscribe(until < 0 ? 0 : max(0, until - __tsMonotonicNanos()))
        _tsStore32(p + 8 + 4 * n, UInt32(truncatingIfNeeded: timer))
    }
    let at = Int32(truncatingIfNeeded: p)
    _wasiPoll(at + 8, Int32(truncatingIfNeeded: until != 0 ? n + 1 : n), at)
    if until != 0 {
        _wasiDrop(timer)
    }
    // The places in the list of those that are ready.
    let ready = Int(_tsLoad32(p))
    let count = Int(_tsLoad32(p + 4))
    i = 0
    while i < count {
        let k = Int(_tsLoad32(ready + 4 * i))
        if k < n {
            _coPush(_word(polls + 16 * k + 8))
            _setWord(polls + 16 * k + 8, 0)
        }
        i += 1
    }
    _coRemovePolls()
    if count > 0 {
        // From `cabi_realloc`: the block's size comes before it.
        _tsFree(ready - 8, _word(ready - 8))
    }
    _tsFree(p, size)
}

/// Removes the pollables without a task from the list.
func _coRemovePolls() {
    let n = _word(_coPollCount())
    let polls = _word(_coPolls())
    var kept = 0
    var i = 0
    while i < n {
        let co = _word(polls + 16 * i + 8)
        if co != 0 {
            _setWord(polls + 16 * kept, _word(polls + 16 * i))
            _setWord(polls + 16 * kept + 8, co)
            kept += 1
        }
        i += 1
    }
    _setWord(_coPollCount(), kept)
}

/// Leaves the running task, which has been parked or made ready. Outside any
/// task, runs the others until it is woken; 0 if nothing can.
func _coLeave() -> Int {
    let co = _coCurrent()
    if co != _coTop() {
        _setWord(_coEnd(), _word(co + 40))
        _setWord(_coMode(), 1)
        return 1
    }
    while _word(co + 16) != 0 {
        if !_coRunNext(true) {
            return 0
        }
    }
    return 1
}

/// Whether the running task is being resumed: it has arrived at the call
/// that suspended it, which returns now.
func _coResumed() -> Bool {
    if _word(_coMode()) != 2 {
        return false
    }
    _setWord(_coMode(), 0)
    return true
}

func _tsCoYield() -> Int {
    if _coResumed() {
        return 1
    }
    let co = _coCurrent()
    if co == _coTop() {
        // After all that are ready by now.
        var ready = 0
        var c = _word(_coHead())
        while c != 0 {
            ready += 1
            c = _word(c)
        }
        let ran = _coRunNext(false)
        while ready > 1 {
            _ = _coRunNext(false)
            ready -= 1
        }
        return ran ? 1 : 0
    }
    _coPush(co)
    return _coLeave()
}

func _tsCoRun() -> Int {
    if _coCurrent() != _coTop() {
        return _tsCoYield()
    }
    _setWord(_coTop() + 16, 1)
    let ran = _coRunNext(true)
    _setWord(_coTop() + 16, 0)
    return ran ? 1 : 0
}

func _tsCoSleep(_ nanoseconds: Int) -> Int {
    if _coResumed() {
        return 1
    }
    if nanoseconds <= 0 {
        _ = _tsCoYield()
        return 1
    }
    let co = _coCurrent()
    let now = __tsMonotonicNanos()
    _setWord(co + 16, 1)
    _coAddTimer(nanoseconds > Int.max - now ? Int.max : now + nanoseconds, co)
    return _coLeave()
}

/// Parks the running task until the host's `pollable` is ready, or a call
/// of `_tsCoUnpoll`.
func _tsCoPoll(_ pollable: Int) -> Int {
    if _coResumed() {
        return 1
    }
    let co = _coCurrent()
    let n = _word(_coPollCount())
    let room = _word(_coPollRoom())
    if (n + 1) * 16 > room {
        let more = max(256, room * 2)
        _setWord(_coPolls(), _growState(_word(_coPolls()), n * 16, room, more))
        _setWord(_coPollRoom(), more)
    }
    let new = _word(_coPolls()) + n * 16
    _setWord(new, pollable)
    _setWord(new + 8, co)
    _setWord(_coPollCount(), n + 1)
    _setWord(co + 16, 1)
    return _coLeave()
}

/// Makes the task ready that waits for `pollable`, which can then be dropped.
func _tsCoUnpoll(_ pollable: Int) {
    let polls = _word(_coPolls())
    var i = 0
    while i < _word(_coPollCount()) {
        if _word(polls + 16 * i) == pollable {
            _coPush(_word(polls + 16 * i + 8))
            _setWord(polls + 16 * i + 8, 0)
        }
        i += 1
    }
    _coRemovePolls()
}

/// The list of parked tasks for an object.
func _coBucket(_ key: Int) -> Int {
    if _word(_coParked()) == 0 {
        _setWord(_coParked(), _allocState(4096))
    }
    let hash = UInt64(truncatingIfNeeded: key) &* 0x9E37_79B9_7F4A_7C15
    return _word(_coParked()) + Int(hash >> 56) * 16
}

/// Adds the running task to those parked on an object.
func _coEnqueue(_ co: Int, _ key: Int) {
    let list = _coBucket(key)
    _setWord(co, 0)
    _setWord(co + 8, key)
    if _word(list) == 0 {
        _setWord(list, co)
    } else {
        _setWord(_word(list + 8), co)
    }
    _setWord(list + 8, co)
}

func _tsCoPark(_ key: Int) -> Int {
    if _coResumed() {
        return 1
    }
    let co = _coCurrent()
    _coEnqueue(co, key)
    _setWord(co + 16, 1)
    return _coLeave()
}

/// Parks the running task (not the code outside any) on an object, but only
/// for a time.
func _tsCoParkFor(_ key: Int, _ nanoseconds: Int) -> Int {
    let co = _coCurrent()
    if _coResumed() {
        let heap = _word(_coTimers())
        var i = 0
        while i < _word(_coTimerCount()) {
            if _word(heap + 24 * i + 16) == co {
                _coDropTimer(i)
                break
            }
            i += 1
        }
        return 1
    }
    let now = __tsMonotonicNanos()
    _coEnqueue(co, key)
    _setWord(co + 16, 2)
    _coAddTimer(nanoseconds > Int.max - now ? Int.max : now + nanoseconds, co)
    return _coLeave()
}

/// What the running task was started with, 0 outside any.
func _tsCoRunning() -> Int {
    let co = _word(_coRunning())
    return co == 0 ? 0 : _word(co + 32)
}

/// Makes the tasks parked on an object ready, in the order they came.
func _tsCoWake(_ key: Int) {
    let list = _coBucket(key)
    var co = _word(list)
    _setWord(list, 0)
    while co != 0 {
        let next = _word(co)
        if _word(co + 8) == key {
            _coPush(co)
        } else {
            _setWord(co, 0)
            if _word(list) == 0 {
                _setWord(list, co)
            } else {
                _setWord(_word(list + 8), co)
            }
            _setWord(list + 8, co)
        }
        co = next
    }
}

// ---- the process: arguments and standard input ------------------------------
// State in scratch memory: the arguments' buffer at 13328 (0 until first
// used) and their count at 13336; standard input's buffer at 13344, the
// offset of its next unread byte at 13352 and the bytes in it at 13360.

func _argsBuf() -> Int { 13328 }
func _argsCount() -> Int { 13336 }
func _inBuf() -> Int { 13344 }
func _inPos() -> Int { 13352 }
func _inLen() -> Int { 13360 }
func _inSize() -> Int { 16384 }

/// Memory for the runtime's own state: never freed, and not counted as a
/// live block.
func _allocState(_ size: Int) -> Int {
    let p = _tsAlloc(size)
    _tsStore64(_heapLive(), _tsLoad64(_heapLive()) &- 1)
    return p
}

func _loadArgs() {
    if _tsLoad64(_argsBuf()) != 0 {
        return
    }
    let sizes = _tsArgsSizes()
    let count = sizes >> 32
    let buf = _allocState((sizes & 0xFFFF_FFFF) + 8 * count + 8)
    _tsArgsGet(buf)
    _tsStore64(_argsBuf(), UInt64(buf))
    _tsStore64(_argsCount(), UInt64(count))
}

func _tsArgCount() -> Int {
    _loadArgs()
    return Int(_tsLoad64(_argsCount()))
}

/// Argument `i` as a string.
func _tsArg(_ i: Int) -> Int {
    _loadArgs()
    var p = Int(_tsLoad64(_argsBuf()))
    var k = 0
    while k < i {
        while _tsLoad8(p) != 0 {
            p += 1
        }
        p += 1
        k += 1
    }
    var n = 0
    while _tsLoad8(p + n) != 0 {
        n += 1
    }
    return _tsStrAppendBytes(0, p, n)
}

/// The next line of standard input as a string, without its line break
/// ("\n" or "\r\n") when `strip`; false at the end of the input.
func _tsReadLine(_ strip: Bool) -> (Bool, Int) {
    var buf = Int(_tsLoad64(_inBuf()))
    if buf == 0 {
        buf = _allocState(_inSize())
        _tsStore64(_inBuf(), UInt64(buf))
    }
    var s = 0
    var any = false
    while true {
        var pos = Int(_tsLoad64(_inPos()))
        var len = Int(_tsLoad64(_inLen()))
        if pos == len {
            len = _tsRead(buf, _inSize())
            pos = 0
            _tsStore64(_inPos(), 0)
            _tsStore64(_inLen(), UInt64(len))
            if len == 0 {
                return (any, s)
            }
        }
        any = true
        let end = _findByte(buf + pos, buf + len, 10) - buf
        if end == len {
            s = _tsStrAppendBytes(s, buf + pos, end - pos)
            _tsStore64(_inPos(), UInt64(len))
            continue
        }
        // The line ends here.
        s = _tsStrAppendBytes(s, buf + pos, strip ? end - pos : end - pos + 1)
        _tsStore64(_inPos(), UInt64(end + 1))
        let n = _tsStrCount(s)
        if strip && n > 0 && _tsLoad8(s + 32 + n - 1) == 13 {
            _tsStore64(s + 16, UInt64(n - 1))
        }
        return (true, s)
    }
}

// ---- files --------------------------------------------------------------------

/// A copy of string `s` followed by a 0 byte, as the host wants a path;
/// free it with `_tsFree(p, _tsStrCount(s) + 1)`.
func _cPath(_ s: Int) -> Int {
    let n = _tsStrCount(s)
    let p = _tsAlloc(n + 1)
    if n > 0 {
        _tsCopyBytes(p, s + 32, n)
    }
    _tsStore8(p + n, 0)
    return p
}

/// Opens the file at path `s` for reading (mode 0) or writing: a handle,
/// or -1.
func _openPath(_ s: Int, _ mode: Int) -> Int {
    let n = _tsStrCount(s)
    let p = _cPath(s)
    let h = _tsFileOpen(p, n, mode)
    _tsFree(p, n + 1)
    return h
}

/// The contents of the file at `path`, or false if it cannot be read.
func _tsReadFile(_ path: Int) -> (Bool, Int) {
    let h = _openPath(path, 0)
    if h < 0 {
        return (false, 0)
    }
    let size = 1024
    let buf = _tsAlloc(size)
    var s = 0
    var ok = true
    while true {
        let got = _tsFileRead(h, buf, size)
        if got < 0 {
            ok = false
            break
        }
        if got == 0 {
            break
        }
        s = _tsStrAppendBytes(s, buf, got)
    }
    _tsFree(buf, size)
    if _tsFileClose(h) != 0 {
        ok = false
    }
    return (ok, s)
}

/// Writes string `s` to the open file `h`: whether it worked.
func _writeText(_ h: Int, _ s: Int) -> Bool {
    let n = _tsStrCount(s)
    var done = 0
    while done < n {
        let wrote = _tsFileWrite(h, s + 32 + done, n - done)
        if wrote <= 0 {
            return false
        }
        done += wrote
    }
    return true
}

/// Replaces the file at `path` with string `s`: whether it worked.
func _tsWriteFile(_ path: Int, _ s: Int) -> Bool {
    let h = _openPath(path, 1)
    if h < 0 {
        return false
    }
    let ok = _writeText(h, s)
    return _tsFileClose(h) == 0 && ok
}

/// Writes string `s` to standard output (`h` is 1), after all that was printed
/// before, or to standard error (2): whether it worked.
func _tsWriteStream(_ h: Int, _ s: Int) -> Bool {
    // This writes what was printed, even if `s` is empty.
    _ = _tsFileWrite(h, s + 32, 0)
    return _writeText(h, s)
}

/// Traps with a message made of strings `prefix` and `s`.
func _tsTrapSaying(_ prefix: Int, _ s: Int) {
    let line = _tsStrAppendByte(_tsStrAppend(_tsStrAppend(0, prefix), s), 10)
    _tsTrapWrite(line + 32, _tsStrCount(line))
}

func _tsFileExists(_ path: Int) -> Bool {
    let h = _openPath(path, 0)
    if h < 0 {
        return false
    }
    _ = _tsFileClose(h)
    return true
}

func _tsRemoveFile(_ path: Int) -> Bool {
    let n = _tsStrCount(path)
    let p = _cPath(path)
    let r = _tsFileRemove(p, n)
    _tsFree(p, n + 1)
    return r == 0
}
