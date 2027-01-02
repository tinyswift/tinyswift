// The library code that only programs lowered by lower.swift use, in the
// Swift that it lowers: a section of the library like those that
// `tinyswift library-source` prints. Functions whose names start with
// `__ir` are single instructions, and those that start with `_ts` are in
// the runtime library (src/ir/runtime.swift).

// `x` as a `U`: the same bits.
func __irCast<T, U>(_ x: T) -> U { fatalError() }
// Takes the value out of `x`, which is left with 0.
func __irTake<T, U>(_ x: inout T) -> U { fatalError() }
func __irIsZero<T>(_ x: T) -> Bool { fatalError() }
// `out` followed by what `print` shows for `x` inside another value.
func __irShow<T>(_ out: String, _ x: T) -> String { fatalError() }
func __irEqual<T>(_ a: T, _ b: T) -> Bool { fatalError() }
func __irHash<T>(_ x: T) -> Int { fatalError() }
func __tsHash<T>(_ x: T) -> Int { return __irHash(x) }
func __irSetShared<T>(_ a: [T], _ i: Int, _ x: T) { fatalError() }
func __irRawLoad<T>(_ a: [UInt8], _ offset: Int) -> T { fatalError() }
func __irRawStore<T>(_ a: [UInt8], _ offset: Int, _ x: T) { fatalError() }
// Makes room for `n` (more than 0) more items.
func __irRoom<T>(_ xs: inout [T], _ n: Int) { fatalError() }
// The address, less 32, of an item that may be changed there.
func __irPlace<T>(_ xs: inout [T], _ i: Int) -> Int { fatalError() }
func __irNow(_ wall: Bool) -> Int { fatalError() }
func __irByte(_ s: String, _ i: Int) -> UInt8 { fatalError() }
func __irAppendByte(_ s: inout String, _ b: UInt8) { fatalError() }
func __irRepairUTF8(_ s: inout String) { fatalError() }
func __tsVolatileLoad<T>(_ address: UInt) -> T { fatalError() }
func __tsVolatileStore<T>(_ address: UInt, _ x: T) { fatalError() }

func _tsStrCount(_ s: String) -> Int { fatalError() }
func _tsGraphemeEnd(_ s: String, _ i: Int) -> Int { fatalError() }
func _tsLastGrapheme(_ s: String) -> Int { fatalError() }
func _tsSubstring(_ s: String, _ i: Int, _ j: Int) -> String { fatalError() }
func _tsStrMoveEnd(_ s: String, _ i: Int, _ new: String) { fatalError() }
func _tsStrByteAt(_ s: String, _ i: Int) -> UInt8 { fatalError() }
func _tsScalarStart(_ s: String, _ i: Int) -> Int { fatalError() }
func _tsGraphemeStart(_ s: String, _ end: Int) -> Int { fatalError() }
func _tsCharacterAt(_ s: String, _ i: Int) -> Character { fatalError() }
func _tsNextPiece(_ s: String, _ start: Int, _ separator: Character) -> (Int, Int) { fatalError() }
func _tsFindCharacter(_ s: String, _ start: Int, _ c: Character) -> Int { fatalError() }
func _tsHashCombine(_ h: Int, _ x: Int) -> Int { fatalError() }
func _tsCharAscii(_ c: String) -> Int { fatalError() }
func _tsArgCount() -> Int { fatalError() }
func _tsArg(_ i: Int) -> String { fatalError() }
func _tsReadLine(_ strip: Bool) -> (Bool, String) { fatalError() }
func _tsReadFile(_ path: String) -> (Bool, String) { fatalError() }
func _tsWriteFile(_ path: String, _ text: String) -> Bool { fatalError() }
func _tsFileExists(_ path: String) -> Bool { fatalError() }
func _tsRemoveFile(_ path: String) -> Bool { fatalError() }
func _tsWriteStream(_ h: Int, _ s: String) -> Bool { fatalError() }

func __tsArgCount() -> Int {
    return _tsArgCount()
}

func __tsArg(_ i: Int) -> String {
    return _tsArg(i)
}

func __tsReadLine(_ strip: Bool) -> String? {
    let (ok, line) = _tsReadLine(strip)
    return ok ? line : nil
}

func __tsReadFile(_ path: String) -> String? {
    let (ok, text) = _tsReadFile(path)
    return ok ? text : nil
}

func __tsWriteFile(_ path: String, _ text: String) -> Bool {
    return _tsWriteFile(path, text)
}

func __tsFileExists(_ path: String) -> Bool {
    return _tsFileExists(path)
}

func __tsRemoveFile(_ path: String) -> Bool {
    return _tsRemoveFile(path)
}

func __tsWriteStream(_ h: Int, _ s: String) -> Bool {
    return _tsWriteStream(h, s)
}

func __tsMonotonicNanos() -> Int {
    return __irNow(false)
}

func __tsWallNanos() -> Int {
    return __irNow(true)
}

func __tsRandomShared() -> UInt64 {
    return 0
}

func _tsDoubleFromBits(_ bits: UInt64) -> Double { fatalError() }
func _tsDoubleBits(_ x: Double) -> UInt64 { fatalError() }

func __intSignum(_ x: Int) -> Int {
    return x > 0 ? 1 : x < 0 ? -1 : 0
}

// ---- strings -------------------------------------------------------------

func __strCharacters(_ s: String) -> [Character] {
    var out: [Character] = []
    let n = _tsStrCount(s)
    var i = 0
    while i < n {
        let end = _tsGraphemeEnd(s, i)
        out.append(__irCast(_tsSubstring(s, i, end)))
        i = end
    }
    return out
}

func __strFromCharacters(_ cs: [Character]) -> String {
    var out = ""
    for c in cs {
        out += String(c)
    }
    return out
}

func __strFirst(_ s: String) -> Character? {
    if _tsStrCount(s) == 0 {
        return nil
    }
    let c: Character = __irCast(_tsSubstring(s, 0, _tsGraphemeEnd(s, 0)))
    return c
}

func __strLast(_ s: String) -> Character? {
    let n = _tsStrCount(s)
    if n == 0 {
        return nil
    }
    let c: Character = __irCast(_tsSubstring(s, _tsLastGrapheme(s), n))
    return c
}

func __strUTF8(_ s: String) -> [UInt8] {
    var out: [UInt8] = []
    for i in 0..<_tsStrCount(s) {
        out.append(__irByte(s, i))
    }
    return out
}

func __strDecoding(_ bytes: [UInt8]) -> String {
    var out = ""
    for b in bytes {
        __irAppendByte(&out, b)
    }
    if !bytes.isEmpty {
        __irRepairUTF8(&out)
    }
    return out
}

// (Bytes that are not UTF-8 stay as they are.)
func __tsStringFromBytes(_ bytes: [UInt8]) -> String {
    var out = ""
    for b in bytes {
        __irAppendByte(&out, b)
    }
    return out
}

func __charIsASCII(_ c: String) -> Bool {
    return _tsCharAscii(c) >= 0
}

func __charASCII(_ c: String) -> UInt8? {
    let a = _tsCharAscii(c)
    return a < 0 ? nil : UInt8(a)
}

func __charNumber(_ c: String) -> Int? {
    let a = _tsCharAscii(c)
    return a >= 48 && a <= 57 ? a - 48 : nil
}

func __strToCharacter(_ s: String) -> Character {
    let n = _tsStrCount(s)
    if n <= 0 {
        fatalError("Can't form a Character from an empty String")
    }
    if _tsGraphemeEnd(s, 0) != n {
        fatalError("Can't form a Character from a String containing more than one extended grapheme cluster")
    }
    return __irCast(s)
}

// Where an object is.
func __tsObjectBits<T>(_ x: T) -> Int {
    return __irCast(x)
}

// Where an object is, that one more reference keeps, and the object there with
// that reference.
func __tsKept<T>(_ x: T) -> Int {
    var y = x
    return __irTake(&y)
}

func __tsTaken<T>(_ bits: Int) -> T {
    var b = bits
    return __irTake(&b)
}

// How many references there are to the object at `bits`.
func __tsReferences(_ bits: Int) -> Int {
    // (What is loaded from an array comes after its header.)
    return __irRawLoad(__irCast(bits), -32)
}

// The library's `UnsafeMutableRawPointer(bitPattern:)` checks for 0.
func __tsRawFromBits(_ x: Int) -> UnsafeMutableRawPointer {
    return __irCast(x)
}

// Changes an element of an array that a `MutableSpan` shares.
func __tsSetShared<T>(_ a: [T], _ i: Int, _ x: T) {
    __irSetShared(a, i, x)
}

func __tsGetShared<T>(_ a: [T], _ i: Int) -> T {
    return a[i]
}

// The bytes of an array's elements, for `RawSpan`.
func __tsRawItems<T>(_ a: [T]) -> [UInt8] {
    return __irCast(a)
}

// The value of `size` bytes at `offset`, which need not be a multiple of it.
func __tsRawLoad<T>(_ a: [UInt8], _ width: Int, _ offset: Int, _ size: Int) -> T {
    if offset % size == 0 {
        return __irRawLoad(a, offset)
    }
    let whole: [UInt64] = [0]
    let bytes: [UInt8] = __tsRawItems(whole)
    for i in 0..<size {
        let byte: UInt8 = __irRawLoad(a, offset + i)
        __irRawStore(bytes, i, byte)
    }
    return __irRawLoad(bytes, 0)
}

func __tsRawStore<T>(_ a: [UInt8], _ width: Int, _ offset: Int, _ size: Int, _ x: T) {
    if offset % size == 0 {
        __irRawStore(a, offset, x)
        return
    }
    let whole: [UInt64] = [0]
    let bytes: [UInt8] = __tsRawItems(whole)
    __irRawStore(bytes, 0, x)
    for i in 0..<size {
        let byte: UInt8 = __irRawLoad(bytes, i)
        __irRawStore(a, offset + i, byte)
    }
}

// ---- tasks ---------------------------------------------------------------

// Calls of the C runtime that gives each task its own stack (src/coro.rs);
// see `Lower.taskCall`.
func __tsActorEnter<A>(_ actor: A) -> Int { fatalError() }
func __tsActorLeave<A>(_ actor: A, _ before: Int) { fatalError() }
func __tsCoSpawn(_ co: __Coroutine, _ parallel: Bool) { fatalError() }
func __tsCoYield() -> Int { fatalError() }
func __tsCoSleep(_ nanoseconds: Int) -> Int { fatalError() }
func __tsCoCurrent() -> Int { fatalError() }
func __tsCoSelf() -> __Coroutine { fatalError() }
func __tsCoParkFor<T>(_ x: T, _ nanoseconds: Int) -> Int { fatalError() }
func __tsCoPark<T>(_ x: T) -> Int { fatalError() }
func __tsCoLock<T>(_ x: T) { fatalError() }
func __tsCoUnlock<T>(_ x: T) { fatalError() }
func __tsCoWake<T>(_ x: T) { fatalError() }
func __tsMutexLock<T>(_ x: T) { fatalError() }
func __tsMutexUnlock<T>(_ x: T) { fatalError() }

// The value of `x`, which nothing may use until it has another.
func __tsTakeValue<T>(_ x: inout T) -> T {
    return __irTake(&x)
}

// ---- arrays --------------------------------------------------------------

func __arrShow<T>(_ out: inout String, _ xs: [T]) {
    out += "["
    for i in 0..<xs.count {
        if i > 0 {
            out += ", "
        }
        out = __irShow(__irTake(&out), xs[i])
    }
    out += "]"
}

func __arrEqual<T>(_ a: [T], _ b: [T]) -> Bool {
    if a.count != b.count {
        return false
    }
    for i in 0..<a.count {
        if !__irEqual(a[i], b[i]) {
            return false
        }
    }
    return true
}

func __arrHash<T>(_ xs: [T]) -> Int {
    var h = xs.count
    for x in xs {
        h = _tsHashCombine(h, __irHash(x))
    }
    return h
}

func __arrAppendAll<T>(_ xs: inout [T], _ ys: [T]) {
    if xs.__capacity == 0 {
        xs = ys
        return
    }
    if ys.isEmpty {
        return
    }
    __irRoom(&xs, ys.count)
    for y in ys {
        xs.append(y)
    }
}

func __arrReserve<T>(_ xs: inout [T], _ n: Int) {
    if n > xs.count {
        __irRoom(&xs, n - xs.count)
    }
}

func __arrRepeating<T>(_ x: T, _ n: Int) -> [T] {
    if n < 0 {
        fatalError("Can't construct Array with count < 0")
    }
    var out: [T] = []
    if n > 0 {
        __irRoom(&out, n)
    }
    for _ in 0..<n {
        out.append(x)
    }
    return out
}

func __arrInsert<T>(_ xs: inout [T], _ x: T, _ i: Int) {
    if i < 0 || i > xs.count {
        fatalError("Array index is out of range")
    }
    xs.append(x)
    var k = xs.count - 1
    while k > i {
        xs.swapAt(k, k - 1)
        k -= 1
    }
}

func __arrPop<T>(_ xs: inout [T]) -> T {
    let last = xs.count - 1
    let x = xs[last]
    __irDropLast(&xs)
    return x
}

// Shortens an array by one item.
func __irDropLast<T>(_ xs: inout [T]) { fatalError() }

func __arrRemove<T>(_ xs: inout [T], _ i: Int) -> T {
    if i < 0 || i >= xs.count {
        fatalError("Index out of range")
    }
    var k = i
    while k < xs.count - 1 {
        xs.swapAt(k, k + 1)
        k += 1
    }
    return __arrPop(&xs)
}

func __arrRemoveFirst<T>(_ xs: inout [T]) -> T {
    if xs.isEmpty {
        fatalError("Can't remove first element from an empty collection")
    }
    return __arrRemove(&xs, 0)
}

func __arrRemoveLast<T>(_ xs: inout [T]) -> T {
    if xs.isEmpty {
        fatalError("Can't remove last element from an empty collection")
    }
    return __arrPop(&xs)
}

func __arrRemoveAll<T>(_ xs: inout [T]) {
    xs = []
}

func __arrPopLast<T>(_ xs: inout [T]) -> T? {
    if xs.isEmpty {
        return nil
    }
    return __arrPop(&xs)
}

func __arrSwap<T>(_ xs: inout [T], _ i: Int, _ j: Int) {
    let x = xs[i]
    xs[i] = xs[j]
    xs[j] = x
}

func __arrContains<T>(_ xs: [T], _ x: T) -> Bool {
    for y in xs {
        if __irEqual(x, y) {
            return true
        }
    }
    return false
}

func __arrFirstIndex<T>(_ xs: [T], _ x: T) -> Int? {
    for i in 0..<xs.count {
        if __irEqual(xs[i], x) {
            return i
        }
    }
    return nil
}

func __arrFirstIndexWhere<T>(_ xs: [T], _ f: (T) throws -> Bool) rethrows -> Int? {
    for i in 0..<xs.count {
        if try f(xs[i]) {
            return i
        }
    }
    return nil
}

func __arrReversed<T>(_ xs: [T]) -> [T] {
    var out: [T] = []
    var i = xs.count
    while i > 0 {
        i -= 1
        out.append(xs[i])
    }
    return out
}

func __arrSorted<T: Comparable>(_ xs: [T]) -> [T] {
    return __tsSortedBy(xs) { $0 < $1 }
}

func __arrSort<T: Comparable>(_ xs: inout [T]) {
    xs = __arrSorted(xs)
}

func __arrMin<T: Comparable>(_ xs: [T]) -> T? {
    var out: T? = nil
    for x in xs {
        if let y = out {
            if x < y {
                out = x
            }
        } else {
            out = x
        }
    }
    return out
}

func __arrMax<T: Comparable>(_ xs: [T]) -> T? {
    var out: T? = nil
    for x in xs {
        if let y = out {
            if y < x {
                out = x
            }
        } else {
            out = x
        }
    }
    return out
}

func __arrJoined(_ xs: [String], _ separator: String = "") -> String {
    var out = ""
    for i in 0..<xs.count {
        if i > 0 {
            out += separator
        }
        out += xs[i]
    }
    return out
}

func __arrEnumerated<T>(_ xs: [T]) -> [(offset: Int, element: T)] {
    var out: [(offset: Int, element: T)] = []
    for i in 0..<xs.count {
        out.append((offset: i, element: xs[i]))
    }
    return out
}

// ---- dictionaries --------------------------------------------------------

// What a `[K: V]` that isn't empty holds: its entries in the order they
// were added, with a hash of -1 once removed, and a hash table of their
// places, plus 1.
struct __Dict<K, V> {
    var keys: [K] = []
    var values: [V] = []
    var hashes: [Int] = []
    var slots: [Int] = []
    var count = 0

    // The place of the entry of `key`, whose hash is `h`, or -1.
    func find(_ key: K, _ h: Int) -> Int {
        let mask = slots.count - 1
        var i = h & mask
        while true {
            let s = slots[i]
            if s == 0 {
                return -1
            }
            if hashes[s - 1] == h && __irEqual(keys[s - 1], key) {
                return s - 1
            }
            i = (i + 1) & mask
        }
    }

    mutating func place(_ h: Int, _ entry: Int) {
        let mask = slots.count - 1
        var i = h & mask
        while slots[i] != 0 {
            i = (i + 1) & mask
        }
        slots[i] = entry + 1
    }

    // Makes the table fit `n` entries, without those removed.
    mutating func rebuild(_ n: Int) {
        if count < hashes.count {
            var ks: [K] = []
            var vs: [V] = []
            var hs: [Int] = []
            for i in 0..<hashes.count {
                if hashes[i] >= 0 {
                    ks.append(keys[i])
                    vs.append(values[i])
                    hs.append(hashes[i])
                }
            }
            keys = ks
            values = vs
            hashes = hs
        }
        var size = 8
        while size * 3 < n * 4 {
            size *= 2
        }
        slots = __arrRepeating(0, size)
        for i in 0..<hashes.count {
            place(hashes[i], i)
        }
    }

    mutating func add(_ key: K, _ value: V, _ h: Int) {
        if (hashes.count + 1) * 4 > slots.count * 3 {
            rebuild(2 * (count + 1))
        }
        place(h, hashes.count)
        keys.append(key)
        values.append(value)
        hashes.append(h)
        count += 1
    }

    mutating func remove(_ i: Int) {
        let key: K = __irTake(&keys[i])
        let value: V = __irTake(&values[i])
        hashes[i] = -1
        count -= 1
    }
}

func __dictHash<K>(_ key: K) -> Int {
    return __irHash(key) & 0x7FFF_FFFF_FFFF
}

func __dictGet<K, V>(_ d: [K: V], _ key: K) -> V? {
    if __irIsZero(d) {
        return nil
    }
    let t: __Dict<K, V> = __irCast(d)
    let i = t.find(key, __dictHash(key))
    if i < 0 {
        return nil
    }
    return t.values[i]
}

// Takes the dictionary out of `d`.
func __dictOpen<K, V>(_ d: inout [K: V]) -> __Dict<K, V> {
    if __irIsZero(d) {
        var t = __Dict<K, V>()
        t.rebuild(4)
        return t
    }
    return __irTake(&d)
}

func __dictSet<K, V>(_ d: inout [K: V], _ key: K, _ value: V?) {
    if value == nil && __irIsZero(d) {
        return
    }
    var t = __dictOpen(&d)
    let h = __dictHash(key)
    let i = t.find(key, h)
    if let v = value {
        if i < 0 {
            t.add(key, v, h)
        } else {
            t.values[i] = v
        }
    } else if i >= 0 {
        t.remove(i)
    }
    if t.count > 0 {
        d = __irTake(&t)
    }
}

func __dictAdd<K, V>(_ d: inout [K: V], _ key: K, _ value: V) {
    var t = __dictOpen(&d)
    let h = __dictHash(key)
    if t.find(key, h) >= 0 {
        fatalError("Dictionary literal contains duplicate keys")
    }
    t.add(key, value, h)
    d = __irTake(&t)
}

// The value for `key`, which `__dictSet` puts back once it is changed.
func __dictTake<K, V>(_ d: inout [K: V], _ key: K) -> V? {
    if __irIsZero(d) {
        return nil
    }
    var t = __dictOpen(&d)
    let i = t.find(key, __dictHash(key))
    if i < 0 {
        d = __irTake(&t)
        return nil
    }
    let v: V = __irTake(&t.values[i])
    d = __irTake(&t)
    return v
}

// Where the value for `key` is, to be changed there; `other` is added if
// there is none.
func __dictPlace<K, V>(_ d: inout [K: V], _ key: K, _ other: V) -> Int {
    var t = __dictOpen(&d)
    let h = __dictHash(key)
    var i = t.find(key, h)
    if i < 0 {
        t.add(key, other, h)
        i = t.hashes.count - 1
    }
    let place = __irPlace(&t.values, i)
    d = __irTake(&t)
    return place
}

func __dictUpdate<K, V>(_ d: inout [K: V], _ key: K, _ value: V) -> V? {
    let old = __dictGet(d, key)
    __dictSet(&d, key, value)
    return old
}

func __dictRemove<K, V>(_ d: inout [K: V], _ key: K) -> V? {
    let old = __dictGet(d, key)
    __dictSet(&d, key, nil)
    return old
}

func __dictCount<K, V>(_ d: [K: V]) -> Int {
    if __irIsZero(d) {
        return 0
    }
    let t: __Dict<K, V> = __irCast(d)
    return t.count
}

func __dictKeys<K, V>(_ d: [K: V]) -> [K] {
    var out: [K] = []
    if !__irIsZero(d) {
        let t: __Dict<K, V> = __irCast(d)
        for i in 0..<t.keys.count {
            if t.hashes[i] >= 0 {
                out.append(t.keys[i])
            }
        }
    }
    return out
}

func __dictValues<K, V>(_ d: [K: V]) -> [V] {
    var out: [V] = []
    if !__irIsZero(d) {
        let t: __Dict<K, V> = __irCast(d)
        for i in 0..<t.keys.count {
            if t.hashes[i] >= 0 {
                out.append(t.values[i])
            }
        }
    }
    return out
}

func __dictPairs<K, V>(_ d: [K: V]) -> [(key: K, value: V)] {
    var out: [(key: K, value: V)] = []
    if !__irIsZero(d) {
        let t: __Dict<K, V> = __irCast(d)
        for i in 0..<t.keys.count {
            if t.hashes[i] >= 0 {
                out.append((key: t.keys[i], value: t.values[i]))
            }
        }
    }
    return out
}

func __dictShow<K, V>(_ out: inout String, _ d: [K: V]) {
    let pairs = __dictPairs(d)
    out += pairs.isEmpty ? "[:" : "["
    for i in 0..<pairs.count {
        if i > 0 {
            out += ", "
        }
        out = __irShow(__irTake(&out), pairs[i].key)
        out += ": "
        out = __irShow(__irTake(&out), pairs[i].value)
    }
    out += "]"
}

func __dictEqual<K, V>(_ a: [K: V], _ b: [K: V]) -> Bool {
    let pairs = __dictPairs(a)
    if pairs.count != __dictCount(b) {
        return false
    }
    for p in pairs {
        guard let v = __dictGet(b, p.key) else {
            return false
        }
        if !__irEqual(v, p.value) {
            return false
        }
    }
    return true
}
