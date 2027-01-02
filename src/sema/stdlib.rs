//! The part of the standard library written in Swift: command-line
//! arguments and standard input, and with `import Foundation`, files. It
//! reaches the process through builtins (`__tsArgCount`, `__tsArg`,
//! `__tsReadLine`, `__tsReadFile`, ...) that every backend implements. A
//! program's own declaration of one of these names wins.

use crate::ast::{Arg, CallTarget, Callee, Expr, ExprKind, FILE_GLOBALS, FuncDecl, Item, Program};
use crate::diag::{Diagnostic, Result};

/// Slices, and the members of built-in types that `library_members` finds.
const MEMBERS: &str = concat!(
    include_str!("members.swift"),
    "\n",
    include_str!("numbers.swift"),
    "\n",
    include_str!("cases.swift"),
    "\n",
    include_str!("substring.swift")
);
/// Raw values, literals and option sets.
const LITERALS: &str = include_str!("literals.swift");

/// `Collection` and what refines it.
const ARITHMETIC: &str = include_str!("arithmetic.swift");
const STRIDEABLE: &str = include_str!("strideable.swift");
const DISPATCH: &str = include_str!("dispatch.swift");
const THREADS: &str = include_str!("threads.swift");
const NUMBERS: &str = include_str!("number_protocols.swift");
const COLLECTIONS: &str = include_str!("collections.swift");
const MORE: &str = include_str!("more.swift");
const MORE_COLLECTIONS: &str = include_str!("more_collections.swift");
const BUFFERS: &str = include_str!("buffers.swift");

const PRELUDE: &str = r#"struct __NoValue: Error {}
func __tsOrNone<T>(_ value: T?) throws(__NoValue) -> T {
    guard let value else { throw __NoValue() }
    return value
}
enum CommandLine {
    static var argc: Int32 { Int32(__tsArgCount()) }
    static var arguments: [String] {
        var args: [String] = []
        for i in 0..<__tsArgCount() {
            args.append(__tsArg(i))
        }
        return args
    }
}
func __tsArraySlice<T>(_ a: [T], _ lo: Int, _ hi: Int) -> [T] {
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    precondition(lo >= 0 && hi <= a.count, "Index out of range")
    var r: [T] = []
    var i = lo
    while i < hi {
        r.append(a[i])
        i += 1
    }
    return r
}
func __tsArraySliceThrough<T>(_ a: [T], _ lo: Int, _ hi: Int) -> [T] {
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    precondition(hi < a.count, "Index out of range")
    return __tsArraySlice(a, lo, hi + 1)
}
func __tsArraySliceFrom<T>(_ a: [T], _ lo: Int) -> [T] {
    return __tsArraySlice(a, lo, a.count)
}
func __tsRawFromBitsOpt(_ x: Int) -> UnsafeMutableRawPointer? {
    if x == 0 {
        return nil
    }
    return __tsRawFromBits(x)
}
func __tsConstRawFromBitsOpt(_ x: Int) -> UnsafeRawPointer? {
    if x == 0 {
        return nil
    }
    return UnsafeRawPointer(__tsRawFromBits(x))
}
func __tsToggle(_ b: inout Bool) {
    b = !b
}
func __tsArrayRemoveFirstN<T>(_ a: inout [T], _ k: Int) {
    precondition(k >= 0, "Number of elements to remove should be non-negative")
    precondition(a.count >= k, "Can't remove more items from a collection than it contains")
    a = __tsArraySlice(a, k, a.count)
}
func __tsArrayRemoveLastN<T>(_ a: inout [T], _ k: Int) {
    precondition(k >= 0, "Number of elements to remove should be non-negative")
    precondition(a.count >= k, "Can't remove more items from a collection than it contains")
    a = __tsArraySlice(a, 0, a.count - k)
}
func __tsParseInt(_ text: String, _ radix: Int) -> Int? {
    precondition(radix >= 2 && radix <= 36, "Radix not in range 2...36")
    var value = 0
    var negative = false
    var first = true
    var digits = 0
    for c in text {
        if first {
            first = false
            if c == "-" || c == "+" {
                negative = c == "-"
                continue
            }
        }
        guard let a = c.asciiValue else {
            return nil
        }
        var d = 36
        if a >= 48 && a <= 57 {
            d = Int(a) - 48
        } else if a >= 97 && a <= 122 {
            d = Int(a) - 87
        } else if a >= 65 && a <= 90 {
            d = Int(a) - 55
        }
        if d >= radix {
            return nil
        }
        if negative {
            if value < (Int.min + d) / radix {
                return nil
            }
            value = value * radix - d
        } else {
            if value > (Int.max - d) / radix {
                return nil
            }
            value = value * radix + d
        }
        digits += 1
    }
    return digits == 0 ? nil : value
}
func __tsCollect<S: Sequence>(_ s: S) -> [S.Element] {
    var r: [S.Element] = []
    for x in s {
        r.append(x)
    }
    return r
}
// `x.take()` on an optional (see `Checker::call`).
func __tsTake<T: ~Copyable>(_ o: inout T?) -> T? {
    let v = o
    o = nil
    return v
}
// Array methods called with a closure that throws (see
// `Checker::throwing_array_method`).
func __tsMap<T, U>(_ xs: [T], _ f: (T) throws -> U) rethrows -> [U] {
    var out: [U] = []
    for x in xs { out.append(try f(x)) }
    return out
}
func __tsCompactMap<T, U>(_ xs: [T], _ f: (T) throws -> U?) rethrows -> [U] {
    var out: [U] = []
    for x in xs {
        if let y = try f(x) { out.append(y) }
    }
    return out
}
func __tsFilter<T>(_ xs: [T], _ f: (T) throws -> Bool) rethrows -> [T] {
    var out: [T] = []
    for x in xs {
        if try f(x) { out.append(x) }
    }
    return out
}
func __tsRemoveAllWhere<T>(_ xs: inout [T], _ f: (T) throws -> Bool) rethrows {
    var kept: [T] = []
    for x in xs { if !(try f(x)) { kept.append(x) } }
    xs = kept
}
func __tsSortBy<T>(_ xs: inout [T], _ less: (T, T) throws -> Bool) rethrows {
    xs = try __tsSortedBy(xs, less)
}
func __tsSortedBy<T>(_ xs: [T], _ less: (T, T) throws -> Bool) rethrows -> [T] {
    var from = xs
    let n = xs.count
    var width = 8
    var first = 0
    while first < n {
        var i = first + 1
        while i < min(first + width, n) {
            var j = i
            while j > first {
                if !(try less(from[j], from[j - 1])) { break }
                from.swapAt(j, j - 1)
                j -= 1
            }
            i += 1
        }
        first += width
    }
    while width < n {
        var to: [T] = []
        var start = 0
        while start < n {
            let middle = min(start + width, n)
            let end = min(start + 2 * width, n)
            var i = start
            var j = middle
            if j < end {
                if !(try less(from[j], from[j - 1])) { j = end }
            }
            let sorted = j == end
            while i < middle && j < end {
                if try less(from[j], from[i]) { to.append(from[j]); j += 1 } else { to.append(from[i]); i += 1 }
            }
            let rest = sorted ? end : middle
            while i < rest { to.append(from[i]); i += 1 }
            while j < end { to.append(from[j]); j += 1 }
            start = end
        }
        from = to
        width *= 2
    }
    return from
}
func __tsForEach<T>(_ xs: [T], _ f: (T) throws -> Void) rethrows {
    for x in xs { try f(x) }
}
@_extern(c, "round") func __tsCRound(_ x: Double) -> Double
@_extern(c, "rint") func __tsCRint(_ x: Double) -> Double
@_extern(c, "floor") func __tsCFloor(_ x: Double) -> Double
@_extern(c, "ceil") func __tsCCeil(_ x: Double) -> Double
@_extern(c, "trunc") func __tsCTrunc(_ x: Double) -> Double
@_extern(c, "sqrt") func __tsCSqrt(_ x: Double) -> Double
@_extern(c, "fabs") func __tsCFabs(_ x: Double) -> Double
enum FloatingPointRoundingRule {
    case toNearestOrAwayFromZero
    case toNearestOrEven
    case up
    case down
    case towardZero
    case awayFromZero
}
func __tsRounded(_ x: Double) -> Double {
    return __tsCRound(x)
}
func __tsRoundedBy(_ x: Double, _ rule: FloatingPointRoundingRule) -> Double {
    switch rule {
    case .toNearestOrAwayFromZero:
        return __tsCRound(x)
    case .toNearestOrEven:
        return __tsCRint(x)
    case .up:
        return __tsCCeil(x)
    case .down:
        return __tsCFloor(x)
    case .towardZero:
        return __tsCTrunc(x)
    case .awayFromZero:
        return x < 0 ? __tsCFloor(x) : __tsCCeil(x)
    }
}
func __tsSquareRoot(_ x: Double) -> Double {
    return __tsCSqrt(x)
}
// The exact remainder of x / y truncated toward zero (C's fmod): each
// step subtracts y * 2^k from r with y * 2^k <= r < y * 2^(k+1), which
// is exact.
func __tsTruncatingRemainder(_ x: Double, dividingBy y: Double) -> Double {
    if x != x || y != y || x == Double.infinity || x == -Double.infinity || y == 0 {
        let zero = 0.0
        return zero / zero
    }
    var r = __tsCFabs(x)
    let ay = __tsCFabs(y)
    while r >= ay {
        var m = ay
        while m * 2 <= r && m * 2 != Double.infinity {
            m = m * 2
        }
        r = r - m
    }
    return x < 0 ? -r : x == 0 ? x : r
}
func __tsIsNaN(_ x: Double) -> Bool {
    return x != x
}
func __tsIsInfinite(_ x: Double) -> Bool {
    return x == Double.infinity || x == -Double.infinity
}
func __tsIsFinite(_ x: Double) -> Bool {
    return x == x && !__tsIsInfinite(x)
}
func __tsIsZero(_ x: Double) -> Bool {
    return x == 0
}
func __tsMagnitude(_ x: Double) -> Double {
    return __tsCFabs(x)
}
func __tsDoubleDescription(_ x: Double) -> String {
    return "\(x)"
}
func __tsIntDescription(_ x: Int) -> String {
    return "\(x)"
}
func __tsIsMultiple(_ x: Int, of other: Int) -> Bool {
    if other == 0 {
        return x == 0
    }
    if other == -1 {
        return true
    }
    return x % other == 0
}
func __tsRadixString<T: BinaryInteger>(_ value: T, radix: Int = 10, uppercase: Bool = false) -> String {
    precondition(radix >= 2 && radix <= 36, "Radix must be between 2 and 36")
    let digits = Array(uppercase ? "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" : "0123456789abcdefghijklmnopqrstuvwxyz")
    if value == 0 {
        return "0"
    }
    var out: [Character] = []
    var v = UInt64(value.magnitude)
    let by = UInt64(radix)
    while v != 0 {
        out.append(digits[Int(v % by)])
        v /= by
    }
    if value < 0 {
        out.append("-")
    }
    out.reverse()
    return String(out)
}
func __tsBitsOf(_ x: UInt64, _ width: Int) -> UInt64 {
    return width == 64 ? x : x & ((UInt64(1) << UInt64(width)) - 1)
}
func __tsLeadingZeroBits(_ x: UInt64, _ width: Int) -> Int {
    var v = __tsBitsOf(x, width)
    var significant = 0
    while v != 0 {
        significant += 1
        v = v >> 1
    }
    return width - significant
}
func __tsTrailingZeroBits(_ x: UInt64, _ width: Int) -> Int {
    var v = __tsBitsOf(x, width)
    if v == 0 {
        return width
    }
    var n = 0
    while v & 1 == 0 {
        n += 1
        v = v >> 1
    }
    return n
}
func __tsNonzeroBits(_ x: UInt64, _ width: Int) -> Int {
    var v = __tsBitsOf(x, width)
    var n = 0
    while v != 0 {
        n += Int(v & 1)
        v = v >> 1
    }
    return n
}
func __tsBitWidth(_ x: UInt64, _ width: Int) -> Int {
    return width
}
func __tsClampSigned(_ x: Int, _ lo: Int, _ hi: Int) -> Int {
    return x < lo ? lo : (x > hi ? hi : x)
}
func __tsClampUnsigned(_ x: UInt64, _ hi: UInt64) -> UInt64 {
    return x > hi ? hi : x
}
func __tsDoubleBitPattern(_ x: Double) -> UInt64 {
    return _tsDoubleBits(x)
}
func __tsDoubleFromBitPattern(_ bits: UInt64) -> Double {
    return _tsDoubleFromBits(bits)
}
enum FloatingPointSign {
    case plus
    case minus
}
func __tsSign(_ x: Double) -> FloatingPointSign {
    return x < 0 || (x == 0 && 1.0 / x < 0) ? .minus : .plus
}
func __tsSignum(_ x: Int) -> Int {
    return x > 0 ? 1 : (x < 0 ? -1 : 0)
}
func __tsQuotientAndRemainder(_ x: Int, dividingBy other: Int) -> (quotient: Int, remainder: Int) {
    return (x / other, x % other)
}
func __tsStrDropFirst(_ s: String, _ k: Int = 1) -> Substring {
    return Substring(s).dropFirst(k)
}
func __tsStrDropLast(_ s: String, _ k: Int = 1) -> Substring {
    return Substring(s).dropLast(k)
}
func __tsStrPrefix(_ s: String, _ k: Int) -> Substring {
    return Substring(s).prefix(k)
}
func __tsStrSuffix(_ s: String, _ k: Int) -> Substring {
    return Substring(s).suffix(k)
}
// The byte offset `k` characters after or before the offset `i`, or the
// end of `s` that is nearer.
func __tsStrAdvance(_ s: String, _ i: Int, _ k: Int) -> Int {
    let n = _tsStrCount(s)
    var at = i
    var left = k
    while left > 0 && at < n {
        at = _tsGraphemeEnd(s, at)
        left -= 1
    }
    return at
}
func __tsStrRetreat(_ s: String, _ i: Int, _ k: Int) -> Int {
    var at = i
    var left = k
    while left > 0 && at > 0 {
        at = _tsGraphemeStart(s, at)
        left -= 1
    }
    return at
}
// `String.Index`: the offset of a character's first byte.
struct __StringIndex: Comparable {
    let _offset: Int
    static func < (a: __StringIndex, b: __StringIndex) -> Bool {
        return a._offset < b._offset
    }
    static func == (a: __StringIndex, b: __StringIndex) -> Bool {
        return a._offset == b._offset
    }
}
// The offset that `i` stands for in `s`. An index of another string may be
// inside a scalar here; as in Swift, it then means the scalar.
func __tsStrOffset(_ s: String, _ i: __StringIndex) -> Int {
    precondition(i._offset >= 0 && i._offset <= _tsStrCount(s), "String index is out of bounds")
    return _tsScalarStart(s, i._offset)
}
func __tsStrStartIndex(_ s: String) -> __StringIndex {
    return __StringIndex(_offset: 0)
}
func __tsStrEndIndex(_ s: String) -> __StringIndex {
    return __StringIndex(_offset: _tsStrCount(s))
}
func __tsStrIndexAfter(_ s: String, after i: __StringIndex) -> __StringIndex {
    precondition(i._offset < _tsStrCount(s), "String index is out of bounds")
    return __StringIndex(_offset: _tsGraphemeEnd(s, __tsStrOffset(s, i)))
}
// Where the character starts that the offset `o` is in.
func __tsStrCharacterStart(_ s: String, _ o: Int) -> Int {
    if o == 0 || o == _tsStrCount(s) || _tsStrByteAt(s, o) < 128 && _tsStrByteAt(s, o) != 10 {
        return o
    }
    let start = _tsGraphemeStart(s, o)
    return _tsGraphemeEnd(s, start) > o ? start : o
}
func __tsStrIndexBefore(_ s: String, before i: __StringIndex) -> __StringIndex {
    let o = __tsStrCharacterStart(s, __tsStrOffset(s, i))
    precondition(o > 0, "String index is out of bounds")
    return __StringIndex(_offset: _tsGraphemeStart(s, o))
}
func __tsStrIndexOffset(_ s: String, _ i: __StringIndex, offsetBy n: Int) -> __StringIndex {
    var at = i
    var left = n
    while left > 0 {
        at = __tsStrIndexAfter(s, after: at)
        left -= 1
    }
    while left < 0 {
        at = __tsStrIndexBefore(s, before: at)
        left += 1
    }
    return at
}
func __tsStrIndexOffsetLimited(
    _ s: String, _ i: __StringIndex, offsetBy n: Int, limitedBy limit: __StringIndex
) -> __StringIndex? {
    var at = i
    var left = n
    while left > 0 {
        if at == limit {
            return nil
        }
        at = __tsStrIndexAfter(s, after: at)
        left -= 1
    }
    while left < 0 {
        if at == limit {
            return nil
        }
        at = __tsStrIndexBefore(s, before: at)
        left += 1
    }
    return at
}
func __tsStrDistance(_ s: String, from a: __StringIndex, to b: __StringIndex) -> Int {
    if b < a {
        return -__tsStrDistance(s, from: b, to: a)
    }
    let end = __tsStrOffset(s, b)
    var at = __tsStrOffset(s, a)
    var n = 0
    while at < end {
        at = _tsGraphemeEnd(s, at)
        n += 1
    }
    return n
}
func __tsStrCharAt(_ s: String, _ i: __StringIndex) -> Character {
    precondition(i._offset < _tsStrCount(s), "String index is out of bounds")
    return _tsCharacterAt(s, __tsStrOffset(s, i))
}
func __tsStrFirstIndexOf(_ s: String, of x: Character) -> __StringIndex? {
    return __tsStrFirstIndexWhere(s) { $0 == x }
}
func __tsStrFirstIndexWhere(_ s: String, where test: (Character) throws -> Bool) rethrows -> __StringIndex? {
    let n = _tsStrCount(s)
    var i = 0
    while i < n {
        if try test(_tsCharacterAt(s, i)) {
            return __StringIndex(_offset: i)
        }
        i = _tsGraphemeEnd(s, i)
    }
    return nil
}
func __tsStrLastIndexOf(_ s: String, of x: Character) -> __StringIndex? {
    var i = _tsStrCount(s)
    while i > 0 {
        i = _tsGraphemeStart(s, i)
        if _tsCharacterAt(s, i) == x {
            return __StringIndex(_offset: i)
        }
    }
    return nil
}
func __tsStrSliceIndex(_ s: String, _ lo: __StringIndex, _ hi: __StringIndex) -> Substring {
    precondition(
        lo._offset >= 0 && lo._offset <= hi._offset && hi._offset <= _tsStrCount(s),
        "String index range is out of bounds")
    return Substring(__base: s, __lo: _tsScalarStart(s, lo._offset), __hi: _tsScalarStart(s, hi._offset))
}
func __tsStrSliceAll(_ s: String) -> Substring {
    return Substring(s)
}
func __tsStrSliceThrough(_ s: String, _ lo: __StringIndex, _ hi: __StringIndex) -> Substring {
    return __tsStrSliceIndex(s, lo, __tsStrIndexAfter(s, after: hi))
}
func __tsStrInRange(_ s: String, _ r: Range<__StringIndex>) -> Substring {
    return __tsStrSliceIndex(s, r.lowerBound, r.upperBound)
}
func __tsStrInClosedRange(_ s: String, _ r: ClosedRange<__StringIndex>) -> Substring {
    return __tsStrSliceThrough(s, r.lowerBound, r.upperBound)
}
func __tsStrPrefixUpTo(_ s: String, upTo i: __StringIndex) -> Substring {
    return __tsStrSliceIndex(s, __StringIndex(_offset: 0), i)
}
func __tsStrPrefixThrough(_ s: String, through i: __StringIndex) -> Substring {
    return __tsStrPrefixUpTo(s, upTo: __tsStrIndexAfter(s, after: i))
}
func __tsStrSuffixFrom(_ s: String, from i: __StringIndex) -> Substring {
    return __tsStrSliceIndex(s, i, __tsStrEndIndex(s))
}
func __tsStrSplit(
    _ s: String, separator: Character, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
) -> [Substring] {
    return Substring(s).split(
        separator: separator, maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences)
}
func __tsStrSplitWhere(
    _ s: String, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true,
    whereSeparator isSeparator: (Character) throws -> Bool
) rethrows -> [Substring] {
    return try Substring(s).split(
        maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences, whereSeparator: isSeparator)
}
func __tsStrStarts(_ s: String, with prefix: String) -> Bool {
    return s.hasPrefix(prefix)
}
// Where `target` starts in `cs` at `i`.
func __tsStrMatches(_ cs: [Character], _ i: Int, _ target: [Character]) -> Bool {
    if i + target.count > cs.count {
        return false
    }
    var j = 0
    while j < target.count {
        if cs[i + j] != target[j] {
            return false
        }
        j += 1
    }
    return true
}
// Where the plain text `target` starts in `s` at byte `i`, as whole characters.
func __tsStrMatchesPlain(_ s: String, _ i: Int, _ target: String) -> Bool {
    let m = _tsStrCount(target)
    if i + m > _tsStrCount(s) {
        return false
    }
    var j = 0
    while j < m {
        if _tsStrByteAt(s, i + j) != _tsStrByteAt(target, j) {
            return false
        }
        j += 1
    }
    return _tsGraphemeEnd(s, i + m - 1) == i + m
}
func __tsStrReplacingPlain(_ s: String, _ target: String, with replacement: String) -> String {
    let n = _tsStrCount(s)
    let first = _tsStrByteAt(target, 0)
    var out = ""
    var copied = 0
    var i = 0
    while i < n {
        if _tsStrByteAt(s, i) == first && __tsStrMatchesPlain(s, i, target) {
            if i > copied {
                out += _tsSubstring(s, copied, i)
            }
            out += replacement
            i += _tsStrCount(target)
            copied = i
        } else {
            i = _tsGraphemeEnd(s, i)
        }
    }
    if copied == 0 {
        return s
    }
    if n > copied {
        out += _tsSubstring(s, copied, n)
    }
    return out
}
func __tsStrReplacing(_ s: String, _ target: String, with replacement: String) -> String {
    let m = _tsStrCount(target)
    if m == 0 {
        return s
    }
    var k = 0
    while k < m && _tsStrByteAt(target, k) < 128 {
        k += 1
    }
    if k == m {
        return __tsStrReplacingPlain(s, target, with: replacement)
    }
    let cs = Array(s)
    let ts = Array(target)
    var out = ""
    var i = 0
    while i < cs.count {
        if __tsStrMatches(cs, i, ts) {
            out += replacement
            i += ts.count
        } else {
            out.append(cs[i])
            i += 1
        }
    }
    return out
}
func __tsOptionalMap<T, U>(_ x: T?, _ transform: (T) throws -> U) rethrows -> U? {
    if let v = x {
        return try transform(v)
    }
    return nil
}
func __tsOptionalFlatMap<T, U>(_ x: T?, _ transform: (T) throws -> U?) rethrows -> U? {
    if let v = x {
        return try transform(v)
    }
    return nil
}
func __tsFlatMap<T, U>(_ xs: [T], _ transform: (T) throws -> [U]) rethrows -> [U] {
    var out: [U] = []
    for x in xs {
        out.append(contentsOf: try transform(x))
    }
    return out
}
func __tsFlatMap<T, S: Sequence>(_ xs: [T], _ transform: (T) throws -> S) rethrows -> [S.Element] {
    var out: [S.Element] = []
    for x in xs {
        for y in try transform(x) {
            out.append(y)
        }
    }
    return out
}
// `String(decoding: units, as: UTF16.self)`
func __tsStringOfUTF16<S: Sequence>(_ units: S) -> String where S.Element == UInt16 {
    var out: [UInt8] = []
    var high: UInt32 = 0
    for unit in units {
        let u = UInt32(unit)
        if high != 0 && u >= 0xdc00 && u < 0xe000 {
            out += __tsScalarUTF8(0x10000 + ((high - 0xd800) << 10) + (u - 0xdc00))
            high = 0
            continue
        }
        if high != 0 {
            out += __tsScalarUTF8(0xfffd)
            high = 0
        }
        if u >= 0xd800 && u < 0xdc00 {
            high = u
        } else {
            out += __tsScalarUTF8(u >= 0xdc00 && u < 0xe000 ? 0xfffd : u)
        }
    }
    if high != 0 {
        out += __tsScalarUTF8(0xfffd)
    }
    return String(decoding: out, as: UTF8.self)
}
func __tsStringOfUTF32<S: Sequence>(_ units: S) -> String where S.Element == UInt32 {
    var out: [UInt8] = []
    for u in units {
        out += __tsScalarUTF8(u > 0x10ffff || (u >= 0xd800 && u < 0xe000) ? 0xfffd : u)
    }
    return String(decoding: out, as: UTF8.self)
}
// `String(validating: units, as: UTF8.self)`: what isn't valid would have
// been replaced.
func __tsValidUTF8<S: Sequence>(_ units: S) -> String? where S.Element == UInt8 {
    let bytes = Array(units)
    let text = String(decoding: bytes, as: UTF8.self)
    return Array(text.utf8) == bytes ? text : nil
}
func __tsValidUTF8<S: Sequence>(_ units: S) -> String? where S.Element == Int8 {
    return __tsValidUTF8(units.map { UInt8(bitPattern: $0) })
}
func __tsValidUTF16<S: Sequence>(_ units: S) -> String? where S.Element == UInt16 {
    let all = Array(units)
    let text = __tsStringOfUTF16(all)
    return Array(text.utf16) == all ? text : nil
}
func __tsValidUTF32<S: Sequence>(_ units: S) -> String? where S.Element == UInt32 {
    let all = Array(units)
    return all.contains { $0 > 0x10ffff || ($0 >= 0xd800 && $0 < 0xe000) } ? nil : __tsStringOfUTF32(all)
}
// Arguments that are passed as C's pointers: `f(&x)`, `f([1, 2])` and
// `f("text")` (see `pointer_arguments.rs`).
func __tsWithInout<T, V, R>(
    _ x: inout T, _ values: V, _ body: (UnsafeMutablePointer<T>, V) throws -> R
) rethrows -> R {
    let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
    p[0] = x
    defer {
        x = p[0]
        p.deallocate()
    }
    return try body(p, values)
}
func __tsWithInoutArray<T, V, R>(
    _ xs: inout [T], _ values: V, _ body: (UnsafeMutablePointer<T>, V) throws -> R
) rethrows -> R {
    let p = __tsCopied(xs)
    defer {
        for i in 0..<xs.count {
            xs[i] = p[i]
        }
        p.deallocate()
    }
    return try body(p, values)
}
func __tsWithArray<T, R>(_ xs: [T], _ body: (UnsafeMutablePointer<T>) throws -> R) rethrows -> R {
    let p = __tsCopied(xs)
    defer { p.deallocate() }
    return try body(p)
}
func __tsWithText<R>(_ s: String, _ body: (UnsafeMutablePointer<Int8>) throws -> R) rethrows -> R {
    return try __tsWithArray(s.utf8.map { Int8(bitPattern: $0) } + [0], body)
}
func __tsWithBytes<R>(_ s: String, _ body: (UnsafeMutablePointer<UInt8>) throws -> R) rethrows -> R {
    return try __tsWithArray(Array(s.utf8) + [0], body)
}
func __tsCopied<T>(_ xs: [T]) -> UnsafeMutablePointer<T> {
    let p = UnsafeMutablePointer<T>.allocate(capacity: xs.count)
    for i in 0..<xs.count {
        p[i] = xs[i]
    }
    return p
}
// Collections where the program uses one of other types (see
// collection_values.rs).
func __tsElementsAs<T, U>(_ xs: [T], _ element: (T) -> U) -> [U] {
    return xs.map(element)
}
func __tsValuesAs<K: Hashable, T, U>(_ xs: [K: T], _ element: (T) -> U) -> [K: U] {
    return xs.mapValues(element)
}
// `x as? [Any]` of an `x` that holds an array or dictionary of another type.
func __tsCastAll<T, U>(_ xs: [T], _ cast: (T) -> U?) -> [U]? {
    var out: [U] = []
    for x in xs {
        guard let y = cast(x) else {
            return nil
        }
        out.append(y)
    }
    return out
}
func __tsCastEntries<K: Hashable, V, L: Hashable, W>(
    _ entries: [K: V], _ key: (K) -> L?, _ value: (V) -> W?
) -> [L: W]? {
    var out: [L: W] = [:]
    for (k, v) in entries {
        guard let l = key(k), let w = value(v) else {
            return nil
        }
        out[l] = w
    }
    return out
}
func __tsLastIndexOf<T: Equatable>(_ xs: [T], _ x: T) -> Int? {
    var i = xs.count - 1
    while i >= 0 {
        if xs[i] == x {
            return i
        }
        i -= 1
    }
    return nil
}
func __tsLastIndexWhere<T>(_ xs: [T], _ test: (T) throws -> Bool) rethrows -> Int? {
    var i = xs.count - 1
    while i >= 0 {
        if try test(xs[i]) {
            return i
        }
        i -= 1
    }
    return nil
}
func __tsLastWhere<T>(_ xs: [T], _ test: (T) throws -> Bool) rethrows -> T? {
    var i = xs.count - 1
    while i >= 0 {
        if try test(xs[i]) {
            return xs[i]
        }
        i -= 1
    }
    return nil
}
func zip<S: Sequence, T: Sequence>(_ first: S, _ second: T) -> [(S.Element, T.Element)] {
    // (One of them may not end.)
    var others = second.makeIterator()
    var out: [(S.Element, T.Element)] = []
    for a in first {
        guard let b = others.next() else {
            break
        }
        out.append((a, b))
    }
    return out
}
// `zip(first, 1...)`
func __tsZipFrom<S: Sequence>(_ first: S, _ second: PartialRangeFrom<Int>) -> [(S.Element, Int)] {
    var out: [(S.Element, Int)] = []
    for a in first {
        out.append((a, second.lowerBound + out.count))
    }
    return out
}
func __tsMaxComparable<T: Comparable>(_ a: T, _ b: T) -> T {
    return b < a ? a : b
}
func __tsMinComparable<T: Comparable>(_ a: T, _ b: T) -> T {
    return b < a ? b : a
}
func __tsMinBy<T>(_ xs: [T], _ less: (T, T) throws -> Bool) rethrows -> T? {
    var best: T? = nil
    for x in xs {
        if let b = best {
            if try less(x, b) { best = x }
        } else {
            best = x
        }
    }
    return best
}
func __tsMaxBy<T>(_ xs: [T], _ less: (T, T) throws -> Bool) rethrows -> T? {
    var best: T? = nil
    for x in xs {
        if let b = best {
            if try less(b, x) { best = x }
        } else {
            best = x
        }
    }
    return best
}
func __tsAllSatisfy<T>(_ xs: [T], _ f: (T) throws -> Bool) rethrows -> Bool {
    for x in xs {
        if !(try f(x)) { return false }
    }
    return true
}
func __tsContainsWhere<T>(_ xs: [T], _ f: (T) throws -> Bool) rethrows -> Bool {
    for x in xs {
        if try f(x) { return true }
    }
    return false
}
func __tsFirstWhere<T>(_ xs: [T], _ f: (T) throws -> Bool) rethrows -> T? {
    for x in xs {
        if try f(x) { return x }
    }
    return nil
}
func __tsReduce<T, R>(_ xs: [T], _ initial: R, _ f: (R, T) throws -> R) rethrows -> R {
    var acc = initial
    for x in xs { acc = try f(acc, x) }
    return acc
}
// `[weak x]` and `[unowned x]` captures hold the reference in a box.
final class __WeakBox<T: AnyObject> {
    weak var value: T?
    init(_ value: T?) { self.value = value }
}
final class __UnownedBox<T: AnyObject> {
    unowned let value: T
    init(_ value: T) { self.value = value }
}
// Key paths: see `sema/key_paths.rs`.
struct KeyPath<Root, Value>: Hashable {
    let __get: (Root) -> Value
    // `.a[1].b`, which tells key paths with the same root apart.
    let __id: String
    // How to set it, for a key path that is one of the kinds below too.
    let __set: ((inout Root, Value) -> Void)?
    let __ref: ((Root, Value) -> Void)?
    func __read(_ root: Root) -> Value {
        return __get(root)
    }
    static func == (a: KeyPath<Root, Value>, b: KeyPath<Root, Value>) -> Bool {
        return a.__id == b.__id
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__id)
    }
    var debugDescription: String {
        return __tsPathText(Root.self, __id)
    }
    func appending<Next>(path: KeyPath<Value, Next>) -> KeyPath<Root, Next> {
        let first = __get
        let next = path.__get
        let set = path.__ref
        var ref: ((Root, Next) -> Void)? = nil
        if let set = set {
            ref = { (root: Root, value: Next) in set(first(root), value) }
        }
        return KeyPath<Root, Next>(__get: { (root: Root) in next(first(root)) }, __id: __id + path.__id, __set: nil, __ref: ref)
    }
    var __asWritable: WritableKeyPath<Root, Value>? {
        if let ref = __ref {
            return WritableKeyPath<Root, Value>(__get: __get, __id: __id, __set: { (root: inout Root, value: Value) in ref(root, value) }, __ref: ref)
        }
        guard let set = __set else { return nil }
        return WritableKeyPath<Root, Value>(__get: __get, __id: __id, __set: set, __ref: nil)
    }
    var __asReference: ReferenceWritableKeyPath<Root, Value>? {
        guard let ref = __ref else { return nil }
        return ReferenceWritableKeyPath<Root, Value>(__get: __get, __id: __id, __set: ref)
    }
}
struct WritableKeyPath<Root, Value>: Hashable {
    let __get: (Root) -> Value
    let __id: String
    let __set: (inout Root, Value) -> Void
    let __ref: ((Root, Value) -> Void)?
    func __read(_ root: Root) -> Value {
        return __get(root)
    }
    func __write(_ root: inout Root, _ value: Value) {
        __set(&root, value)
    }
    static func == (a: WritableKeyPath<Root, Value>, b: WritableKeyPath<Root, Value>) -> Bool {
        return a.__id == b.__id
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__id)
    }
    var debugDescription: String {
        return __tsPathText(Root.self, __id)
    }
    func appending<Next>(path: WritableKeyPath<Value, Next>) -> WritableKeyPath<Root, Next> {
        let (first, next, put, set) = (__get, path.__get, __set, path.__set)
        return WritableKeyPath<Root, Next>(
            __get: { (root: Root) in next(first(root)) }, __id: __id + path.__id,
            __set: { (root: inout Root, value: Next) in
                var part = first(root)
                set(&part, value)
                put(&root, part)
            }, __ref: nil)
    }
    var __asKeyPath: KeyPath<Root, Value> {
        return KeyPath<Root, Value>(__get: __get, __id: __id, __set: __ref == nil ? __set : nil, __ref: __ref)
    }
}
struct ReferenceWritableKeyPath<Root, Value>: Hashable {
    let __get: (Root) -> Value
    let __id: String
    let __set: (Root, Value) -> Void
    func __read(_ root: Root) -> Value {
        return __get(root)
    }
    func __write(_ root: Root, _ value: Value) {
        __set(root, value)
    }
    static func == (a: ReferenceWritableKeyPath<Root, Value>, b: ReferenceWritableKeyPath<Root, Value>) -> Bool {
        return a.__id == b.__id
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__id)
    }
    var debugDescription: String {
        return __tsPathText(Root.self, __id)
    }
    func appending<Next>(path: WritableKeyPath<Value, Next>) -> ReferenceWritableKeyPath<Root, Next> {
        let (first, next, put, set) = (__get, path.__get, __set, path.__set)
        return ReferenceWritableKeyPath<Root, Next>(
            __get: { (root: Root) in next(first(root)) }, __id: __id + path.__id,
            __set: { (root: Root, value: Next) in
                var part = first(root)
                set(&part, value)
                put(root, part)
            })
    }
    var __asKeyPath: KeyPath<Root, Value> {
        return KeyPath<Root, Value>(__get: __get, __id: __id, __set: nil, __ref: __set)
    }
    var __asWritableKeyPath: WritableKeyPath<Root, Value> {
        let set = __set
        return WritableKeyPath<Root, Value>(
            __get: __get, __id: __id, __set: { (root: inout Root, value: Value) in set(root, value) }, __ref: set)
    }
}
func __tsPathText<Root>(_ root: Root.Type, _ id: String) -> String {
    return "\\\(root)\(id)"
}
// A success or a failure (Swift requires `Failure: Error`).
enum Result<Success, Failure> {
    case success(Success)
    case failure(Failure)

    func get() throws(Failure) -> Success {
        switch self {
        case .success(let value):
            return value
        case .failure(let error):
            throw error
        }
    }

    func map<NewSuccess>(_ transform: (Success) -> NewSuccess) -> Result<NewSuccess, Failure> {
        switch self {
        case .success(let value):
            return .success(transform(value))
        case .failure(let error):
            return .failure(error)
        }
    }

    func mapError<NewFailure>(_ transform: (Failure) -> NewFailure) -> Result<Success, NewFailure> {
        switch self {
        case .success(let value):
            return .success(value)
        case .failure(let error):
            return .failure(transform(error))
        }
    }

    func flatMap<NewSuccess>(_ transform: (Success) -> Result<NewSuccess, Failure>) -> Result<NewSuccess, Failure> {
        switch self {
        case .success(let value):
            return transform(value)
        case .failure(let error):
            return .failure(error)
        }
    }

    func flatMapError<NewFailure>(_ transform: (Failure) -> Result<Success, NewFailure>) -> Result<Success, NewFailure> {
        switch self {
        case .success(let value):
            return .success(value)
        case .failure(let error):
            return transform(error)
        }
    }

    init(catching body: () throws(Failure) -> Success) {
        do {
            self = .success(try body())
        } catch {
            self = .failure(error)
        }
    }
}
extension Result: Equatable where Success: Equatable, Failure: Equatable {}
extension Result: Hashable where Success: Hashable, Failure: Hashable {}

// A read-only view of an array's elements (`xs.span`), which may not
// outlive the code that made it: elements `__start..<__start + __count` of
// `__items`.
struct Span<Element> {
    let __items: [Element]
    let __start: Int
    let __count: Int
    init() {
        __items = []
        __start = 0
        __count = 0
    }
    init(__items: [Element]) {
        self.__items = __items
        __start = 0
        __count = __items.count
    }
    init(__items: [Element], __start: Int, __count: Int) {
        self.__items = __items
        self.__start = __start
        self.__count = __count
    }
    var count: Int {
        return __count
    }
    var isEmpty: Bool {
        return __count == 0
    }
    var indices: Range<Int> {
        return 0..<__count
    }
    subscript(position: Int) -> Element {
        if position < 0 || position >= __count {
            fatalError("Index out of range")
        }
        return __tsGetShared(__items, __start + position)
    }
    subscript(unchecked position: Int) -> Element {
        return self[position]
    }
    func extracting(_ bounds: Range<Int>) -> Span<Element> {
        __tsCheckRange(bounds.lowerBound, bounds.upperBound, __count)
        return Span<Element>(__items: __items, __start: __start + bounds.lowerBound, __count: bounds.count)
    }
    func extracting(_ bounds: ClosedRange<Int>) -> Span<Element> {
        return extracting(bounds.lowerBound..<bounds.upperBound + 1)
    }
    func extracting(first maxLength: Int) -> Span<Element> {
        return extracting(0..<__tsAtMost(maxLength, __count))
    }
    func extracting(last maxLength: Int) -> Span<Element> {
        return extracting(__count - __tsAtMost(maxLength, __count)..<__count)
    }
    func extracting(droppingFirst k: Int) -> Span<Element> {
        return extracting(__tsAtMost(k, __count)..<__count)
    }
    func extracting(droppingLast k: Int) -> Span<Element> {
        return extracting(0..<__count - __tsAtMost(k, __count))
    }
}

func __tsCheckRange(_ lo: Int, _ hi: Int, _ count: Int) {
    if lo < 0 || hi > count {
        fatalError("Index range out of bounds")
    }
}

func __tsAtMost(_ n: Int, _ count: Int) -> Int {
    precondition(n >= 0, "Can't have a prefix of negative length")
    return n < count ? n : count
}

// The same for changing the elements in place (`xs.mutableSpan`): the array
// and the span share the elements, which `sema/spans.rs` makes sure only
// one of them uses at a time.
struct MutableSpan<Element>: ~Copyable {
    let __items: [Element]
    let __start: Int
    let __count: Int
    init(__items: [Element], __start: Int, __count: Int) {
        self.__items = __items
        self.__start = __start
        self.__count = __count
    }
    var count: Int {
        return __count
    }
    var isEmpty: Bool {
        return __count == 0
    }
    var indices: Range<Int> {
        return 0..<__count
    }
    subscript(position: Int) -> Element {
        get {
            if position < 0 || position >= __count {
                fatalError("Index out of range")
            }
            return __tsGetShared(__items, __start + position)
        }
        set {
            if position < 0 || position >= __count {
                fatalError("Index out of range")
            }
            __tsSetShared(__items, __start + position, newValue)
        }
    }
    var span: Span<Element> {
        return Span<Element>(__items: __items, __start: __start, __count: __count)
    }
    mutating func swapAt(_ i: Int, _ j: Int) {
        let x = self[i]
        self[i] = self[j]
        self[j] = x
    }
    mutating func update(repeating repeatedValue: Element) {
        for i in 0..<__count {
            __tsSetShared(__items, __start + i, repeatedValue)
        }
    }
    mutating func extracting(_ bounds: Range<Int>) -> MutableSpan<Element> {
        __tsCheckRange(bounds.lowerBound, bounds.upperBound, __count)
        return MutableSpan<Element>(__items: __items, __start: __start + bounds.lowerBound, __count: bounds.count)
    }
    mutating func extracting(_ bounds: ClosedRange<Int>) -> MutableSpan<Element> {
        return extracting(bounds.lowerBound..<bounds.upperBound + 1)
    }
    mutating func extracting(first maxLength: Int) -> MutableSpan<Element> {
        return extracting(0..<__tsAtMost(maxLength, __count))
    }
    mutating func extracting(last maxLength: Int) -> MutableSpan<Element> {
        return extracting(__count - __tsAtMost(maxLength, __count)..<__count)
    }
    mutating func extracting(droppingFirst k: Int) -> MutableSpan<Element> {
        return extracting(__tsAtMost(k, __count)..<__count)
    }
    mutating func extracting(droppingLast k: Int) -> MutableSpan<Element> {
        return extracting(0..<__count - __tsAtMost(k, __count))
    }
}

func __tsMutableSpan<Element>(_ items: inout [Element]) -> MutableSpan<Element> {
    // Gives the array elements of its own.
    if !items.isEmpty {
        items[0] = items[0]
    }
    return MutableSpan<Element>(__items: items, __start: 0, __count: items.count)
}

// The bytes of a span's elements (`span.bytes`). `__items` is the array that
// holds them, whatever its elements are (they take `__width` bytes each):
// only `__tsRawLoad` and `__tsRawStore` may use it. The type checker turns `unsafeLoad` into
// `__load` with the size and alignment of the type, or `__loadStruct`.
struct RawSpan {
    let __items: [UInt8]
    let __width: Int
    let __start: Int
    let __count: Int
    init() {
        __items = []
        __width = 1
        __start = 0
        __count = 0
    }
    init(__items: [UInt8], __width: Int, __start: Int, __count: Int) {
        self.__items = __items
        self.__width = __width
        self.__start = __start
        self.__count = __count
    }
    var byteCount: Int {
        return __count
    }
    var isEmpty: Bool {
        return __count == 0
    }
    var byteOffsets: Range<Int> {
        return 0..<__count
    }
    func __load<T>(_ offset: Int, _ size: Int, _ alignment: Int) -> T {
        __tsCheckBytes(__start, offset, size, alignment, __count)
        return __tsRawLoad(__items, __width, __start + offset, size)
    }
    func __loadStruct<T>(_ offset: Int, _ size: Int, _ alignment: Int) -> T {
        __tsCheckBytes(__start, offset, size, alignment, __count)
        let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
        let bytes = UnsafeMutableRawPointer(p).assumingMemoryBound(to: UInt8.self)
        for i in 0..<size {
            bytes[i] = __tsRawLoad(__items, __width, __start + offset + i, 1)
        }
        let value = p[0]
        p.deallocate()
        return value
    }
    func extracting(_ bounds: Range<Int>) -> RawSpan {
        __tsCheckByteRange(bounds.lowerBound, bounds.upperBound, __count)
        return RawSpan(__items: __items, __width: __width, __start: __start + bounds.lowerBound, __count: bounds.count)
    }
    func extracting(_ bounds: ClosedRange<Int>) -> RawSpan {
        return extracting(bounds.lowerBound..<bounds.upperBound + 1)
    }
    func extracting(first maxLength: Int) -> RawSpan {
        return extracting(0..<__tsAtMost(maxLength, __count))
    }
    func extracting(last maxLength: Int) -> RawSpan {
        return extracting(__count - __tsAtMost(maxLength, __count)..<__count)
    }
    func extracting(droppingFirst k: Int) -> RawSpan {
        return extracting(__tsAtMost(k, __count)..<__count)
    }
    func extracting(droppingLast k: Int) -> RawSpan {
        return extracting(0..<__count - __tsAtMost(k, __count))
    }
}

func __tsCheckByteRange(_ lo: Int, _ hi: Int, _ count: Int) {
    if lo < 0 || hi > count {
        fatalError("Byte offset range out of bounds")
    }
}

func __tsCheckBytes(_ start: Int, _ offset: Int, _ size: Int, _ alignment: Int, _ count: Int) {
    if offset < 0 || offset > count - size {
        fatalError("Byte offset range out of bounds")
    }
    // The elements of an array start at a multiple of 16.
    if (start + offset) % alignment != 0 {
        fatalError("load from misaligned raw pointer")
    }
}

// The same for changing the bytes (`mutableSpan.mutableBytes`).
struct MutableRawSpan: ~Copyable {
    let __items: [UInt8]
    let __width: Int
    let __start: Int
    let __count: Int
    init(__items: [UInt8], __width: Int, __start: Int, __count: Int) {
        self.__items = __items
        self.__width = __width
        self.__start = __start
        self.__count = __count
    }
    var byteCount: Int {
        return __count
    }
    var isEmpty: Bool {
        return __count == 0
    }
    var byteOffsets: Range<Int> {
        return 0..<__count
    }
    var bytes: RawSpan {
        return RawSpan(__items: __items, __width: __width, __start: __start, __count: __count)
    }
    func __load<T>(_ offset: Int, _ size: Int, _ alignment: Int) -> T {
        return bytes.__load(offset, size, alignment)
    }
    func __loadStruct<T>(_ offset: Int, _ size: Int, _ alignment: Int) -> T {
        return bytes.__loadStruct(offset, size, alignment)
    }
    mutating func __store<T>(_ value: T, _ offset: Int, _ size: Int) {
        __tsCheckBytes(__start, offset, size, 1, __count)
        __tsRawStore(__items, __width, __start + offset, size, value)
    }
    mutating func __storeStruct<T>(_ value: T, _ offset: Int, _ size: Int) {
        __tsCheckBytes(__start, offset, size, 1, __count)
        let p = UnsafeMutablePointer<T>.allocate(capacity: 1)
        p[0] = value
        let bytes = UnsafeMutableRawPointer(p).assumingMemoryBound(to: UInt8.self)
        for i in 0..<size {
            __tsRawStore(__items, __width, __start + offset + i, 1, bytes[i])
        }
        p.deallocate()
    }
    mutating func extracting(_ bounds: Range<Int>) -> MutableRawSpan {
        __tsCheckByteRange(bounds.lowerBound, bounds.upperBound, __count)
        return MutableRawSpan(__items: __items, __width: __width, __start: __start + bounds.lowerBound, __count: bounds.count)
    }
    mutating func extracting(_ bounds: ClosedRange<Int>) -> MutableRawSpan {
        return extracting(bounds.lowerBound..<bounds.upperBound + 1)
    }
    mutating func extracting(first maxLength: Int) -> MutableRawSpan {
        return extracting(0..<__tsAtMost(maxLength, __count))
    }
    mutating func extracting(last maxLength: Int) -> MutableRawSpan {
        return extracting(__count - __tsAtMost(maxLength, __count)..<__count)
    }
    mutating func extracting(droppingFirst k: Int) -> MutableRawSpan {
        return extracting(__tsAtMost(k, __count)..<__count)
    }
    mutating func extracting(droppingLast k: Int) -> MutableRawSpan {
        return extracting(0..<__count - __tsAtMost(k, __count))
    }
}

// `s.bytes` for elements of `stride` bytes each: numbers, `Bool`s, ...
func __tsSpanBytes<Element>(_ s: Span<Element>, _ stride: Int) -> RawSpan {
    return RawSpan(
        __items: __tsRawItems(s.__items), __width: stride, __start: s.__start * stride, __count: s.__count * stride)
}

// ... and structs, which are laid out in memory for it as in C.
func __tsStructSpanBytes<Element>(_ s: Span<Element>, _ stride: Int) -> RawSpan {
    let n = s.__count * stride
    var items = [UInt8](repeating: 0, count: n)
    if n > 0 {
        let p = UnsafeMutablePointer<Element>.allocate(capacity: s.__count)
        let bytes = UnsafeMutableRawPointer(p).assumingMemoryBound(to: UInt8.self)
        for i in 0..<n {
            bytes[i] = 0
        }
        for i in 0..<s.__count {
            p[i] = s[i]
        }
        for i in 0..<n {
            items[i] = bytes[i]
        }
        p.deallocate()
    }
    return RawSpan(__items: items, __width: 1, __start: 0, __count: n)
}

func __tsMutableBytes<Element>(_ s: borrowing MutableSpan<Element>, _ stride: Int) -> MutableRawSpan {
    return MutableRawSpan(
        __items: __tsRawItems(s.__items), __width: stride, __start: s.__start * stride, __count: s.__count * stride)
}

// A dictionary's elements, for its `Sequence` methods (`d.sorted(by:)`).
func __tsDictPairs<Key, Value>(_ d: [Key: Value]) -> [(key: Key, value: Value)] {
    var out: [(key: Key, value: Value)] = []
    for (k, v) in d {
        out.append((key: k, value: v))
    }
    return out
}

func __tsDictMapValues<Key, Value, T>(_ d: [Key: Value], _ transform: (Value) -> T) -> [Key: T] {
    var out: [Key: T] = [:]
    for (k, v) in d {
        out[k] = transform(v)
    }
    return out
}

func __tsDictCompactMapValues<Key, Value, T>(_ d: [Key: Value], _ transform: (Value) -> T?) -> [Key: T] {
    var out: [Key: T] = [:]
    for (k, v) in d {
        if let t = transform(v) {
            out[k] = t
        }
    }
    return out
}

func __tsDictFilter<Key, Value>(_ d: [Key: Value], _ isIncluded: ((key: Key, value: Value)) -> Bool) -> [Key: Value] {
    var out: [Key: Value] = [:]
    for (k, v) in d {
        if isIncluded((key: k, value: v)) {
            out[k] = v
        }
    }
    return out
}

func __tsSpan<Element>(_ items: [Element]) -> Span<Element> {
    return Span<Element>(__items: items)
}

// `Set`: the keys of a dictionary (iterated in insertion order, one of
// the orders Swift allows).
struct Set<Element: Hashable>: Sequence, Hashable, CustomStringConvertible {
    var __storage: [Element: Bool]
    init() {
        __storage = [:]
    }
    init(_ elements: [Element]) {
        __storage = [:]
        for e in elements {
            __storage[e] = true
        }
    }
    static func __fromArrayLiteral(_ elements: [Element]) -> Set<Element> {
        return Set<Element>(elements)
    }
    var count: Int {
        return __storage.count
    }
    var isEmpty: Bool {
        return __storage.isEmpty
    }
    var first: Element? {
        return __storage.keys.first
    }
    func randomElement() -> Element? {
        return Array(self).randomElement()
    }
    func contains(_ member: Element) -> Bool {
        return __storage[member] != nil
    }
    mutating func insert(_ newMember: Element) -> (inserted: Bool, memberAfterInsert: Element) {
        if __storage[newMember] != nil {
            return (false, newMember)
        }
        __storage[newMember] = true
        return (true, newMember)
    }
    mutating func update(with newMember: Element) -> Element? {
        let old: Element? = __storage[newMember] != nil ? newMember : nil
        __storage[newMember] = true
        return old
    }
    mutating func remove(_ member: Element) -> Element? {
        if __storage.removeValue(forKey: member) != nil {
            return member
        }
        return nil
    }
    mutating func removeAll(keepingCapacity: Bool = false) {
        __storage = [:]
    }
    mutating func reserveCapacity(_ minimumCapacity: Int) {
    }
    mutating func removeFirst() -> Element {
        guard let x = first else {
            fatalError("Can't remove first element from an empty collection")
        }
        __storage[x] = nil
        return x
    }
    mutating func popFirst() -> Element? {
        guard let x = first else {
            return nil
        }
        __storage[x] = nil
        return x
    }
    func union(_ other: Set<Element>) -> Set<Element> {
        var out = self
        for e in other.__storage.keys {
            out.__storage[e] = true
        }
        return out
    }
    func union<S: Sequence>(_ other: S) -> Set<Element> where S.Element == Element {
        return union(Set<Element>(__tsCollect(other)))
    }
    func intersection(_ other: Set<Element>) -> Set<Element> {
        var out = Set<Element>()
        for e in __storage.keys where other.contains(e) {
            out.__storage[e] = true
        }
        return out
    }
    func intersection<S: Sequence>(_ other: S) -> Set<Element> where S.Element == Element {
        return intersection(Set<Element>(__tsCollect(other)))
    }
    func subtracting(_ other: Set<Element>) -> Set<Element> {
        var out = Set<Element>()
        for e in __storage.keys where !other.contains(e) {
            out.__storage[e] = true
        }
        return out
    }
    func subtracting<S: Sequence>(_ other: S) -> Set<Element> where S.Element == Element {
        return subtracting(Set<Element>(__tsCollect(other)))
    }
    func symmetricDifference(_ other: Set<Element>) -> Set<Element> {
        return subtracting(other).union(other.subtracting(self))
    }
    mutating func formUnion(_ other: Set<Element>) {
        self = union(other)
    }
    mutating func formUnion<S: Sequence>(_ other: S) where S.Element == Element {
        self = union(Set<Element>(__tsCollect(other)))
    }
    mutating func formIntersection(_ other: Set<Element>) {
        self = intersection(other)
    }
    mutating func subtract(_ other: Set<Element>) {
        self = subtracting(other)
    }
    mutating func subtract<S: Sequence>(_ other: S) where S.Element == Element {
        self = subtracting(Set<Element>(__tsCollect(other)))
    }
    mutating func formSymmetricDifference(_ other: Set<Element>) {
        self = symmetricDifference(other)
    }
    func isSubset(of other: Set<Element>) -> Bool {
        for e in __storage.keys where !other.contains(e) {
            return false
        }
        return true
    }
    func isSubset<S: Sequence>(of other: S) -> Bool where S.Element == Element {
        return isSubset(of: Set<Element>(__tsCollect(other)))
    }
    func isSuperset<S: Sequence>(of other: S) -> Bool where S.Element == Element {
        return Set<Element>(__tsCollect(other)).isSubset(of: self)
    }
    func isDisjoint<S: Sequence>(with other: S) -> Bool where S.Element == Element {
        return isDisjoint(with: Set<Element>(__tsCollect(other)))
    }
    func symmetricDifference<S: Sequence>(_ other: S) -> Set<Element> where S.Element == Element {
        return symmetricDifference(Set<Element>(__tsCollect(other)))
    }
    mutating func formIntersection<S: Sequence>(_ other: S) where S.Element == Element {
        self = intersection(Set<Element>(__tsCollect(other)))
    }
    mutating func formSymmetricDifference<S: Sequence>(_ other: S) where S.Element == Element {
        self = symmetricDifference(Set<Element>(__tsCollect(other)))
    }
    func isStrictSubset(of other: Set<Element>) -> Bool {
        return count < other.count && isSubset(of: other)
    }
    func isSuperset(of other: Set<Element>) -> Bool {
        return other.isSubset(of: self)
    }
    func isStrictSuperset(of other: Set<Element>) -> Bool {
        return other.isStrictSubset(of: self)
    }
    func isDisjoint(with other: Set<Element>) -> Bool {
        for e in __storage.keys where other.contains(e) {
            return false
        }
        return true
    }
    func filter(_ isIncluded: (Element) throws -> Bool) rethrows -> Set<Element> {
        var out = Set<Element>()
        for e in __storage.keys where try isIncluded(e) {
            out.__storage[e] = true
        }
        return out
    }
    func makeIterator() -> __SetIterator<Element> {
        return __SetIterator<Element>(__items: Array(__storage.keys), __next: 0)
    }
    static func == (a: Set<Element>, b: Set<Element>) -> Bool {
        return a.count == b.count && a.isSubset(of: b)
    }
    func hash(into hasher: inout Hasher) {
        // (In any order.)
        var all = 0
        for e in __storage.keys {
            all ^= __tsHashValue(e)
        }
        hasher.combine(all)
    }
    var description: String {
        return "\(Array(__storage.keys))"
    }
}
struct __SetIterator<Element>: IteratorProtocol {
    let __items: [Element]
    var __next: Int
    mutating func next() -> Element? {
        if __next == __items.count {
            return nil
        }
        __next += 1
        return __items[__next - 1]
    }
}
// Random numbers: splitmix64, seeded from the clock on first use.
enum __Random {
    static var state: UInt64 = 0
}
func __tsRandomNext() -> UInt64 {
    // With several threads: the next number, in a sequence they share.
    let shared = __tsRandomShared()
    if shared != 0 {
        return shared
    }
    if __Random.state == 0 {
        __Random.state = UInt64(truncatingIfNeeded: ContinuousClock().now._nanoseconds) | 1
    }
    __Random.state = __Random.state &+ 0x9E37_79B9_7F4A_7C15
    var z = __Random.state
    z = (z ^ (z >> 30)) &* 0xBF58_476D_1CE4_E5B9
    z = (z ^ (z >> 27)) &* 0x94D0_49BB_1331_11EB
    return z ^ (z >> 31)
}
// Uniform in 0..<n (n > 0), without modulo bias.
func __tsRandomBelow(_ n: UInt64) -> UInt64 {
    let limit = UInt64.max - UInt64.max % n
    while true {
        let v = __tsRandomNext()
        if v < limit {
            return v % n
        }
    }
}
func __tsRandomInt(_ lower: Int, _ upper: Int, _ closed: Bool) -> Int {
    precondition(closed ? lower <= upper : lower < upper, "Range requires lowerBound <= upperBound")
    let span = UInt64(truncatingIfNeeded: upper &- lower) &+ UInt64(closed ? 1 : 0)
    if span == 0 {
        return Int(truncatingIfNeeded: __tsRandomNext())
    }
    return lower &+ Int(truncatingIfNeeded: __tsRandomBelow(span))
}
func __tsRandomIntIn(_ range: Range<Int>) -> Int {
    return __tsRandomInt(range.lowerBound, range.upperBound, false)
}
func __tsRandomIntIn(_ range: ClosedRange<Int>) -> Int {
    return __tsRandomInt(range.lowerBound, range.upperBound, true)
}
func __tsRandomDouble(_ lower: Double, _ upper: Double, _ closed: Bool) -> Double {
    precondition(closed ? lower <= upper : lower < upper, "Range requires lowerBound <= upperBound")
    let unit = Double(__tsRandomNext() >> 11) / 9_007_199_254_740_992.0
    let r = lower + (upper - lower) * unit
    return !closed && r >= upper ? lower : r
}
func __tsRandomBool() -> Bool {
    return __tsRandomNext() & 1 == 1
}
func __tsRandomElement<T>(_ xs: [T]) -> T? {
    if xs.isEmpty {
        return nil
    }
    return xs[Int(truncatingIfNeeded: __tsRandomBelow(UInt64(truncatingIfNeeded: xs.count)))]
}
func __tsShuffled<T>(_ xs: [T]) -> [T] {
    var out = xs
    __tsShuffle(&out)
    return out
}
func __tsShuffle<T>(_ xs: inout [T]) {
    var i = xs.count - 1
    while i > 0 {
        let j = Int(truncatingIfNeeded: __tsRandomBelow(UInt64(truncatingIfNeeded: i + 1)))
        xs.swapAt(i, j)
        i -= 1
    }
}
// What `x` holds, which is written back to it as if it had changed.
func __tsTouched<T>(_ x: inout T) -> T {
    return x
}
func __tsStringOfBytes<S: Sequence>(_ bytes: S) -> String where S.Element == UInt8 {
    return String(decoding: Array(bytes), as: UTF8.self)
}
// `a > b` and `a <= b` where the order of `a` and `b` matters.
func __tsAbove<T: Comparable>(_ a: T, _ b: T) -> Bool {
    return b < a
}
func __tsAtMost<T: Comparable>(_ a: T, _ b: T) -> Bool {
    return !(b < a)
}
func __tsBetween<T: Comparable>(_ x: T, _ low: T, _ high: T) -> T {
    return x < low ? low : high < x ? high : x
}
protocol RangeExpression {
    associatedtype Bound: Comparable
    func contains(_ element: Bound) -> Bool
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound>
}
struct Range<Bound: Comparable>: Equatable, CustomStringConvertible {
    let lowerBound: Bound
    let upperBound: Bound
    init(uncheckedBounds bounds: (lower: Bound, upper: Bound)) {
        lowerBound = bounds.lower
        upperBound = bounds.upper
    }
    var isEmpty: Bool {
        return lowerBound == upperBound
    }
    func contains(_ element: Bound) -> Bool {
        return lowerBound <= element && element < upperBound
    }
    func overlaps(_ other: Range<Bound>) -> Bool {
        return !isEmpty && !other.isEmpty && lowerBound < other.upperBound && other.lowerBound < upperBound
    }
    func overlaps(_ other: ClosedRange<Bound>) -> Bool {
        return !isEmpty && lowerBound <= other.upperBound && other.lowerBound < upperBound
    }
    func clamped(to limits: Range<Bound>) -> Range<Bound> {
        let lower = __tsBetween(lowerBound, limits.lowerBound, limits.upperBound)
        return Range(uncheckedBounds: (lower, __tsBetween(upperBound, limits.lowerBound, limits.upperBound)))
    }
    static func == (a: Range<Bound>, b: Range<Bound>) -> Bool {
        return a.lowerBound == b.lowerBound && a.upperBound == b.upperBound
    }
    var description: String {
        return "\(lowerBound)..<\(upperBound)"
    }
}
extension Range: CustomDebugStringConvertible where Bound == String {
    var debugDescription: String {
        return "Range(" + __tsReflect(lowerBound) + "..<" + __tsReflect(upperBound) + ")"
    }
}
extension Range: Hashable where Bound: Hashable {
    func hash(into hasher: inout Hasher) {
        hasher.combine(lowerBound)
        hasher.combine(upperBound)
    }
}
extension Range: Sequence where Bound: __Integer {
    var startIndex: Bound {
        return lowerBound
    }
    var endIndex: Bound {
        return upperBound
    }
    var indices: Range<Bound> {
        return self
    }
    init(_ other: ClosedRange<Bound>) {
        self.init(uncheckedBounds: (other.lowerBound, other.upperBound.advanced(by: 1)))
    }
    func index(after i: Bound) -> Bound {
        return i.advanced(by: 1)
    }
    func index(before i: Bound) -> Bound {
        return i.advanced(by: -1)
    }
    func index(_ i: Bound, offsetBy distance: Int) -> Bound {
        return i.advanced(by: distance)
    }
    func distance(from start: Bound, to end: Bound) -> Int {
        return start.distance(to: end)
    }
    subscript(position: Bound) -> Bound {
        precondition(contains(position), "Index out of range")
        return position
    }
    subscript(bounds: Range<Bound>) -> Range<Bound> {
        precondition(lowerBound <= bounds.lowerBound && bounds.upperBound <= upperBound, "Range index out of range")
        return bounds
    }
    func makeIterator() -> __RangeIterator<Bound> {
        return __RangeIterator(_next: lowerBound, _last: lowerBound == upperBound ? lowerBound : upperBound.advanced(by: -1), _done: lowerBound == upperBound)
    }
    var count: Int {
        return lowerBound.distance(to: upperBound)
    }
    var first: Bound? {
        return isEmpty ? nil : lowerBound
    }
    var last: Bound? {
        return isEmpty ? nil : upperBound.advanced(by: -1)
    }
    func min() -> Bound? {
        return first
    }
    func max() -> Bound? {
        return last
    }
    func min(by comesFirst: (Bound, Bound) throws -> Bool) rethrows -> Bound? {
        return try Array(self).min(by: comesFirst)
    }
    func max(by comesFirst: (Bound, Bound) throws -> Bool) rethrows -> Bound? {
        return try Array(self).max(by: comesFirst)
    }
    func count(where test: (Bound) throws -> Bool) rethrows -> Int {
        var n = 0
        for x in self where try test(x) {
            n += 1
        }
        return n
    }
    func firstIndex(of x: Bound) -> Bound? {
        return contains(x) ? x : nil
    }
    func lastIndex(of x: Bound) -> Bound? {
        return contains(x) ? x : nil
    }
    func firstIndex(where test: (Bound) throws -> Bool) rethrows -> Bound? {
        for x in self where try test(x) {
            return x
        }
        return nil
    }
    func lastIndex(where test: (Bound) throws -> Bool) rethrows -> Bound? {
        for x in Array(self).reversed() where try test(x) {
            return x
        }
        return nil
    }
    func prefix(_ n: Int) -> Range<Bound> {
        precondition(n >= 0, "Can't take a prefix of negative length from a collection")
        return __tsRange(lowerBound, n < count ? lowerBound.advanced(by: n) : upperBound)
    }
    func suffix(_ n: Int) -> Range<Bound> {
        precondition(n >= 0, "Can't take a suffix of negative length from a collection")
        return __tsRange(n < count ? upperBound.advanced(by: 0 - n) : lowerBound, upperBound)
    }
    func dropFirst(_ n: Int = 1) -> Range<Bound> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsRange(n < count ? lowerBound.advanced(by: n) : upperBound, upperBound)
    }
    func dropLast(_ n: Int = 1) -> Range<Bound> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsRange(lowerBound, n < count ? upperBound.advanced(by: 0 - n) : lowerBound)
    }
}
extension Range: RangeExpression {
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound> {
        return self
    }
}
extension Range where Bound == Int {
    func randomElement() -> Int? {
        return isEmpty ? nil : __tsRandomInt(lowerBound, upperBound, false)
    }
}
// One-sided ranges as values: `1...`, `..<1` and `...1`.
struct PartialRangeFrom<Bound: Comparable>: RangeExpression {
    let lowerBound: Bound
    init(_ lowerBound: Bound) {
        precondition(lowerBound == lowerBound, "Range cannot have an unordered lower bound.")
        self.lowerBound = lowerBound
    }
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound> {
        return __tsRange(lowerBound, high)
    }
    func contains(_ element: Bound) -> Bool {
        return lowerBound <= element
    }
}
extension PartialRangeFrom: Sequence where Bound == Int {
    func makeIterator() -> __IntsFrom {
        return __IntsFrom(next: lowerBound)
    }
    func prefix(_ n: Int) -> [Int] {
        precondition(n >= 0, "Can't take a prefix of negative length from a sequence")
        return __tsCollect(__tsRange(lowerBound, lowerBound + n))
    }
    func first(where predicate: (Int) throws -> Bool) rethrows -> Int? {
        var i = lowerBound
        while !(try predicate(i)) {
            i += 1
        }
        return i
    }
}
struct __IntsFrom: IteratorProtocol {
    var __next: Int
    init(next: Int) {
        __next = next
    }
    mutating func next() -> Int? {
        let n = __next
        __next += 1
        return n
    }
}
struct PartialRangeUpTo<Bound: Comparable>: RangeExpression {
    let upperBound: Bound
    init(_ upperBound: Bound) {
        precondition(upperBound == upperBound, "Range cannot have an unordered upper bound.")
        self.upperBound = upperBound
    }
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound> {
        return __tsRange(low, upperBound)
    }
    func contains(_ element: Bound) -> Bool {
        return element < upperBound
    }
}
struct PartialRangeThrough<Bound: Comparable>: RangeExpression {
    let upperBound: Bound
    init(_ upperBound: Bound) {
        precondition(upperBound == upperBound, "Range cannot have an unordered upper bound.")
        self.upperBound = upperBound
    }
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound> {
        return __tsRange(low, after(upperBound))
    }
    func contains(_ element: Bound) -> Bool {
        return element <= upperBound
    }
}
struct ClosedRange<Bound: Comparable>: Equatable, CustomStringConvertible {
    let lowerBound: Bound
    let upperBound: Bound
    init(uncheckedBounds bounds: (lower: Bound, upper: Bound)) {
        lowerBound = bounds.lower
        upperBound = bounds.upper
    }
    var isEmpty: Bool {
        return false
    }
    func contains(_ element: Bound) -> Bool {
        return lowerBound <= element && element <= upperBound
    }
    func overlaps(_ other: ClosedRange<Bound>) -> Bool {
        return lowerBound <= other.upperBound && other.lowerBound <= upperBound
    }
    func overlaps(_ other: Range<Bound>) -> Bool {
        return !other.isEmpty && lowerBound < other.upperBound && other.lowerBound <= upperBound
    }
    func clamped(to limits: ClosedRange<Bound>) -> ClosedRange<Bound> {
        let lower = __tsBetween(lowerBound, limits.lowerBound, limits.upperBound)
        return ClosedRange(uncheckedBounds: (lower, __tsBetween(upperBound, limits.lowerBound, limits.upperBound)))
    }
    static func == (a: ClosedRange<Bound>, b: ClosedRange<Bound>) -> Bool {
        return a.lowerBound == b.lowerBound && a.upperBound == b.upperBound
    }
    var description: String {
        return "\(lowerBound)...\(upperBound)"
    }
}
extension ClosedRange: CustomDebugStringConvertible where Bound == String {
    var debugDescription: String {
        return "ClosedRange(" + __tsReflect(lowerBound) + "..." + __tsReflect(upperBound) + ")"
    }
}
extension ClosedRange: Hashable where Bound: Hashable {
    func hash(into hasher: inout Hasher) {
        hasher.combine(lowerBound)
        hasher.combine(upperBound)
    }
}
extension ClosedRange: Sequence where Bound: __Integer {
    var startIndex: Bound {
        return lowerBound
    }
    var endIndex: Bound {
        return upperBound.advanced(by: 1)
    }
    var indices: Range<Bound> {
        return __tsRange(lowerBound, upperBound.advanced(by: 1))
    }
    init(_ other: Range<Bound>) {
        precondition(!other.isEmpty, "Cannot form ClosedRange from an empty Range")
        self.init(uncheckedBounds: (other.lowerBound, other.upperBound.advanced(by: -1)))
    }
    func makeIterator() -> __RangeIterator<Bound> {
        return __RangeIterator(_next: lowerBound, _last: upperBound, _done: false)
    }
    var count: Int {
        return lowerBound.distance(to: upperBound) + 1
    }
    var first: Bound? {
        return lowerBound
    }
    var last: Bound? {
        return upperBound
    }
    func min() -> Bound? {
        return first
    }
    func max() -> Bound? {
        return last
    }
    func min(by comesFirst: (Bound, Bound) throws -> Bool) rethrows -> Bound? {
        return try Array(self).min(by: comesFirst)
    }
    func max(by comesFirst: (Bound, Bound) throws -> Bool) rethrows -> Bound? {
        return try Array(self).max(by: comesFirst)
    }
    func count(where test: (Bound) throws -> Bool) rethrows -> Int {
        var n = 0
        for x in self where try test(x) {
            n += 1
        }
        return n
    }
    func firstIndex(of x: Bound) -> Bound? {
        return contains(x) ? x : nil
    }
    func lastIndex(of x: Bound) -> Bound? {
        return contains(x) ? x : nil
    }
    func firstIndex(where test: (Bound) throws -> Bool) rethrows -> Bound? {
        for x in self where try test(x) {
            return x
        }
        return nil
    }
    func lastIndex(where test: (Bound) throws -> Bool) rethrows -> Bound? {
        for x in Array(self).reversed() where try test(x) {
            return x
        }
        return nil
    }
    func prefix(_ n: Int) -> Range<Bound> {
        precondition(n >= 0, "Can't take a prefix of negative length from a collection")
        return __tsRange(lowerBound, n < count ? lowerBound.advanced(by: n) : upperBound.advanced(by: 1))
    }
    func suffix(_ n: Int) -> Range<Bound> {
        precondition(n >= 0, "Can't take a suffix of negative length from a collection")
        return __tsRange(n < count ? upperBound.advanced(by: 1 - n) : lowerBound, upperBound.advanced(by: 1))
    }
    func dropFirst(_ n: Int = 1) -> Range<Bound> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsRange(n < count ? lowerBound.advanced(by: n) : upperBound.advanced(by: 1), upperBound.advanced(by: 1))
    }
    func dropLast(_ n: Int = 1) -> Range<Bound> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsRange(lowerBound, n < count ? upperBound.advanced(by: 1 - n) : lowerBound)
    }
}
extension ClosedRange: RangeExpression {
    func __within(_ low: Bound, _ high: Bound, _ after: (Bound) -> Bound) -> Range<Bound> {
        return __tsRange(lowerBound, after(upperBound))
    }
}
extension ClosedRange where Bound == Int {
    func randomElement() -> Int? {
        return __tsRandomInt(lowerBound, upperBound, true)
    }
}
struct __RangeIterator<Bound: __Integer>: IteratorProtocol {
    var _next: Bound
    let _last: Bound
    var _done: Bool
    mutating func next() -> Bound? {
        if _done {
            return nil
        }
        let v = _next
        if v == _last {
            _done = true
        } else {
            _next = v.advanced(by: 1)
        }
        return v
    }
}
func __tsRange<Bound: Comparable>(_ lo: Bound, _ hi: Bound) -> Range<Bound> {
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    return Range(uncheckedBounds: (lo, hi))
}
func __tsClosedRange<Bound: Comparable>(_ lo: Bound, _ hi: Bound) -> ClosedRange<Bound> {
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    return ClosedRange(uncheckedBounds: (lo, hi))
}
// What `dropFirst` gives for a sequence, which may go on forever.
struct DropFirstSequence<Base: Sequence>: Sequence {
    let __base: Base
    let __limit: Int
    func makeIterator() -> Base.Iterator {
        var i = __base.makeIterator()
        var left = __limit
        while left > 0 && i.next() != nil {
            left -= 1
        }
        return i
    }
}
func __Sequence_dropFirst<S: Sequence>(_ s: S, _ n: Int = 1) -> DropFirstSequence<S> {
    precondition(n >= 0, "Can't drop a negative number of elements from a sequence")
    return DropFirstSequence<S>(__base: s, __limit: n)
}
struct StrideTo: Sequence {
    let _start: Int
    let _end: Int
    let _stride: Int
    let _closed: Bool
    func makeIterator() -> __StrideIterator {
        return __StrideIterator(_next: _start, _end: _end, _stride: _stride, _closed: _closed, _done: false)
    }
}
struct __StrideIterator: IteratorProtocol {
    var _next: Int
    let _end: Int
    let _stride: Int
    let _closed: Bool
    var _done: Bool
    mutating func next() -> Int? {
        if _done {
            return nil
        }
        let v = _next
        if _stride > 0 ? (_closed ? v > _end : v >= _end) : (_closed ? v < _end : v <= _end) {
            _done = true
            return nil
        }
        let n = v &+ _stride
        if _stride > 0 ? n < v : n > v {
            _done = true
        } else {
            _next = n
        }
        return v
    }
}
func stride(from start: Int, to end: Int, by stride: Int) -> StrideTo {
    precondition(stride != 0, "Stride size must not be zero")
    return StrideTo(_start: start, _end: end, _stride: stride, _closed: false)
}
func stride(from start: Int, through end: Int, by stride: Int) -> StrideTo {
    precondition(stride != 0, "Stride size must not be zero")
    return StrideTo(_start: start, _end: end, _stride: stride, _closed: true)
}
// Floating-point strides: each element is `start + i * stride` (no
// accumulated rounding error), as in Swift.
struct __DoubleStride: Sequence {
    let _start: Double
    let _end: Double
    let _stride: Double
    let _closed: Bool
    func makeIterator() -> __DoubleStrideIterator {
        return __DoubleStrideIterator(_start: _start, _end: _end, _stride: _stride, _closed: _closed, _index: 0)
    }
}
struct __DoubleStrideIterator: IteratorProtocol {
    let _start: Double
    let _end: Double
    let _stride: Double
    let _closed: Bool
    var _index: Int
    mutating func next() -> Double? {
        let v = _start + Double(_index) * _stride
        if _stride > 0 ? (_closed ? v > _end : v >= _end) : (_closed ? v < _end : v <= _end) {
            return nil
        }
        _index += 1
        return v
    }
}
func stride(from start: Double, to end: Double, by stride: Double) -> __DoubleStride {
    precondition(stride != 0, "Stride size must not be zero")
    return __DoubleStride(_start: start, _end: end, _stride: stride, _closed: false)
}
func stride(from start: Double, through end: Double, by stride: Double) -> __DoubleStride {
    precondition(stride != 0, "Stride size must not be zero")
    return __DoubleStride(_start: start, _end: end, _stride: stride, _closed: true)
}
func readLine(strippingNewline: Bool = true) -> String? {
    return __tsReadLine(strippingNewline)
}
struct Duration: Comparable, Hashable, CustomStringConvertible {
    let _nanoseconds: Int
    var components: (seconds: Int64, attoseconds: Int64) {
        return (Int64(_nanoseconds / 1_000_000_000), Int64(_nanoseconds % 1_000_000_000) * 1_000_000_000)
    }
    static var zero: Duration {
        return Duration(_nanoseconds: 0)
    }
    init(_nanoseconds: Int) {
        self._nanoseconds = _nanoseconds
    }
    init(secondsComponent: Int64, attosecondsComponent: Int64) {
        _nanoseconds = Int(secondsComponent) * 1_000_000_000 + Int(attosecondsComponent / 1_000_000_000)
    }
    static func seconds(_ seconds: Int) -> Duration {
        return Duration(_nanoseconds: seconds * 1_000_000_000)
    }
    static func seconds<T: BinaryInteger>(_ seconds: T) -> Duration {
        return Duration(_nanoseconds: Int(seconds) * 1_000_000_000)
    }
    static func milliseconds<T: BinaryInteger>(_ milliseconds: T) -> Duration {
        return Duration(_nanoseconds: Int(milliseconds) * 1_000_000)
    }
    static func microseconds<T: BinaryInteger>(_ microseconds: T) -> Duration {
        return Duration(_nanoseconds: Int(microseconds) * 1_000)
    }
    static func nanoseconds<T: BinaryInteger>(_ nanoseconds: T) -> Duration {
        return Duration(_nanoseconds: Int(nanoseconds))
    }
    static func seconds(_ seconds: Double) -> Duration {
        return Duration(_nanoseconds: Int((seconds * 1_000_000_000).rounded()))
    }
    static func milliseconds(_ milliseconds: Double) -> Duration {
        return Duration(_nanoseconds: Int((milliseconds * 1_000_000).rounded()))
    }
    static func microseconds(_ microseconds: Double) -> Duration {
        return Duration(_nanoseconds: Int((microseconds * 1_000).rounded()))
    }
    static func milliseconds(_ milliseconds: Int) -> Duration {
        return Duration(_nanoseconds: milliseconds * 1_000_000)
    }
    static func microseconds(_ microseconds: Int) -> Duration {
        return Duration(_nanoseconds: microseconds * 1_000)
    }
    static func nanoseconds(_ nanoseconds: Int) -> Duration {
        return Duration(_nanoseconds: nanoseconds)
    }
    static func + (a: Duration, b: Duration) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds + b._nanoseconds)
    }
    static func - (a: Duration, b: Duration) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds - b._nanoseconds)
    }
    static func / (a: Duration, b: Duration) -> Double {
        return Double(a._nanoseconds) / Double(b._nanoseconds)
    }
    static func * (a: Duration, b: Double) -> Duration {
        return Duration(_nanoseconds: Int((Double(a._nanoseconds) * b).rounded()))
    }
    static func / (a: Duration, b: Double) -> Duration {
        return Duration(_nanoseconds: Int((Double(a._nanoseconds) / b).rounded()))
    }
    static func * (a: Duration, b: Int) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds * b)
    }
    static func / (a: Duration, b: Int) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds / b)
    }
    static func __add(_ a: inout Duration, _ b: Duration) {
        a = a + b
    }
    static func __subtract(_ a: inout Duration, _ b: Duration) {
        a = a - b
    }
    static func __multiply(_ a: inout Duration, _ b: Double) {
        a = a * b
    }
    static func __divide(_ a: inout Duration, _ b: Double) {
        a = a / b
    }
    static func __multiply(_ a: inout Duration, _ b: Int) {
        a = a * b
    }
    static func __divide(_ a: inout Duration, _ b: Int) {
        a = a / b
    }
    static func == (a: Duration, b: Duration) -> Bool {
        return a._nanoseconds == b._nanoseconds
    }
    static func < (a: Duration, b: Duration) -> Bool {
        return a._nanoseconds < b._nanoseconds
    }
    var description: String {
        return "\(Double(_nanoseconds) / 1_000_000_000) seconds"
    }
}
struct ContinuousClock {
    struct Instant: Comparable {
        let _nanoseconds: Int
        static var now: ContinuousClock.Instant {
            return ContinuousClock().now
        }
        func duration(to other: ContinuousClock.Instant) -> Duration {
            return Duration(_nanoseconds: other._nanoseconds - _nanoseconds)
        }
        func advanced(by duration: Duration) -> ContinuousClock.Instant {
            return ContinuousClock.Instant(_nanoseconds: _nanoseconds + duration._nanoseconds)
        }
        static func - (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Duration {
            return Duration(_nanoseconds: a._nanoseconds - b._nanoseconds)
        }
        static func + (a: ContinuousClock.Instant, b: Duration) -> ContinuousClock.Instant {
            return ContinuousClock.Instant(_nanoseconds: a._nanoseconds + b._nanoseconds)
        }
        static func - (a: ContinuousClock.Instant, b: Duration) -> ContinuousClock.Instant {
            return ContinuousClock.Instant(_nanoseconds: a._nanoseconds - b._nanoseconds)
        }
        static func __add(_ a: inout ContinuousClock.Instant, _ b: Duration) {
            a = a + b
        }
        static func __subtract(_ a: inout ContinuousClock.Instant, _ b: Duration) {
            a = a - b
        }
        static func == (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Bool {
            return a._nanoseconds == b._nanoseconds
        }
        static func < (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Bool {
            return a._nanoseconds < b._nanoseconds
        }
    }
    init() {}
    var now: ContinuousClock.Instant {
        return ContinuousClock.Instant(_nanoseconds: __tsMonotonicNanos())
    }
    var minimumResolution: Duration {
        return .nanoseconds(1)
    }
    static var now: ContinuousClock.Instant {
        return ContinuousClock().now
    }
    static var continuous: ContinuousClock {
        return ContinuousClock()
    }
    func measure(_ work: () throws -> Void) rethrows -> Duration {
        let start = now
        try work()
        return now - start
    }
    func __measure(_ work: () async throws -> Void) async rethrows -> Duration {
        let start = now
        try await work()
        return now - start
    }
}
struct SuspendingClock {
    struct Instant: Comparable {
        let _nanoseconds: Int
        static var now: SuspendingClock.Instant {
            return SuspendingClock().now
        }
        func duration(to other: SuspendingClock.Instant) -> Duration {
            return Duration(_nanoseconds: other._nanoseconds - _nanoseconds)
        }
        func advanced(by duration: Duration) -> SuspendingClock.Instant {
            return SuspendingClock.Instant(_nanoseconds: _nanoseconds + duration._nanoseconds)
        }
        static func - (a: SuspendingClock.Instant, b: SuspendingClock.Instant) -> Duration {
            return Duration(_nanoseconds: a._nanoseconds - b._nanoseconds)
        }
        static func + (a: SuspendingClock.Instant, b: Duration) -> SuspendingClock.Instant {
            return SuspendingClock.Instant(_nanoseconds: a._nanoseconds + b._nanoseconds)
        }
        static func - (a: SuspendingClock.Instant, b: Duration) -> SuspendingClock.Instant {
            return SuspendingClock.Instant(_nanoseconds: a._nanoseconds - b._nanoseconds)
        }
        static func __add(_ a: inout SuspendingClock.Instant, _ b: Duration) {
            a = a + b
        }
        static func __subtract(_ a: inout SuspendingClock.Instant, _ b: Duration) {
            a = a - b
        }
        static func == (a: SuspendingClock.Instant, b: SuspendingClock.Instant) -> Bool {
            return a._nanoseconds == b._nanoseconds
        }
        static func < (a: SuspendingClock.Instant, b: SuspendingClock.Instant) -> Bool {
            return a._nanoseconds < b._nanoseconds
        }
    }
    init() {}
    var now: SuspendingClock.Instant {
        return SuspendingClock.Instant(_nanoseconds: __tsMonotonicNanos())
    }
    var minimumResolution: Duration {
        return .nanoseconds(1)
    }
    static var now: SuspendingClock.Instant {
        return SuspendingClock().now
    }
    static var suspending: SuspendingClock {
        return SuspendingClock()
    }
    func measure(_ work: () throws -> Void) rethrows -> Duration {
        let start = now
        try work()
        return now - start
    }
    func __measure(_ work: () async throws -> Void) async rethrows -> Duration {
        let start = now
        try await work()
        return now - start
    }
}
enum Unicode {
    struct Scalar: Hashable, Comparable, CustomStringConvertible {
        let value: UInt32
        init(_value: UInt32) {
            value = _value
        }
        var description: String {
            return String(decoding: __tsScalarUTF8(value), as: UTF8.self)
        }
        var isASCII: Bool {
            return value < 128
        }
        static func < (a: Unicode.Scalar, b: Unicode.Scalar) -> Bool {
            return a.value < b.value
        }
    }
}
typealias UnicodeScalar = Unicode.Scalar
func __tsScalarValid(_ v: UInt32) -> Bool {
    return v <= 0x10FFFF && (v < 0xD800 || v > 0xDFFF)
}
func __tsScalar(_ v: UInt32) -> Unicode.Scalar? {
    return __tsScalarValid(v) ? Unicode.Scalar(_value: v) : nil
}
func __tsScalar(_ v: UInt16) -> Unicode.Scalar? {
    return __tsScalar(UInt32(v))
}
func __tsScalar(_ v: Int) -> Unicode.Scalar? {
    return v >= 0 && v <= 0x10FFFF ? __tsScalar(UInt32(v)) : nil
}
func __tsScalar(_ v: UInt8) -> Unicode.Scalar {
    return Unicode.Scalar(_value: UInt32(v))
}
func __tsScalarUTF8(_ v: UInt32) -> [UInt8] {
    if v < 0x80 {
        return [UInt8(v)]
    }
    if v < 0x800 {
        return [UInt8(0xC0 | (v >> 6)), UInt8(0x80 | (v & 0x3F))]
    }
    if v < 0x10000 {
        return [UInt8(0xE0 | (v >> 12)), UInt8(0x80 | ((v >> 6) & 0x3F)), UInt8(0x80 | (v & 0x3F))]
    }
    return [
        UInt8(0xF0 | (v >> 18)), UInt8(0x80 | ((v >> 12) & 0x3F)), UInt8(0x80 | ((v >> 6) & 0x3F)),
        UInt8(0x80 | (v & 0x3F)),
    ]
}
func __tsTextOfScalars(_ scalars: [Unicode.Scalar]) -> String {
    var bytes: [UInt8] = []
    for u in scalars {
        bytes += Array(String(Character(u)).utf8)
    }
    return String(decoding: bytes, as: UTF8.self)
}
func __tsUnicodeScalars(_ s: String) -> [Unicode.Scalar] {
    var out: [Unicode.Scalar] = []
    var v: UInt32 = 0
    var left = 0
    for b in s.utf8 {
        if left > 0 {
            v = (v << 6) | UInt32(b & 0x3F)
            left -= 1
        } else if b < 0x80 {
            v = UInt32(b)
        } else if b < 0xE0 {
            v = UInt32(b & 0x1F)
            left = 1
        } else if b < 0xF0 {
            v = UInt32(b & 0x0F)
            left = 2
        } else {
            v = UInt32(b & 0x07)
            left = 3
        }
        if left == 0 {
            out.append(Unicode.Scalar(_value: v))
        }
    }
    return out
}
"#;

/// The part of Foundation tinyswift provides.
/// `String(format:)`: printf's conversions, with C's exact rounding (the
/// exact decimal expansion of each double, rounded half to even).
const FORMAT: &str = r##"enum __FormatArg {
    case int(Int)
    case double(Double)
    case string(String)
}
func __tsFormatArg(_ value: Int) -> __FormatArg {
    return .int(value)
}
func __tsFormatArg(_ value: Double) -> __FormatArg {
    return .double(value)
}
func __tsFormatArg(_ value: Float) -> __FormatArg {
    return .double(Double(value))
}
func __tsFormatArg(_ value: Int32) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: Int64) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: UInt) -> __FormatArg {
    return .int(Int(truncatingIfNeeded: value))
}
func __tsFormatArg(_ value: UInt32) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: UInt64) -> __FormatArg {
    return .int(Int(truncatingIfNeeded: value))
}
func __tsFormatArg(_ value: UInt8) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: Int8) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: Int16) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: UInt16) -> __FormatArg {
    return .int(Int(value))
}
func __tsFormatArg(_ value: String) -> __FormatArg {
    return .string(value)
}
// The exact decimal digits of |x| (finite), most significant first, and
// how many of them follow the decimal point.
func __tsExactDecimal(_ x: Double) -> ([Int], Int) {
    var v = x < 0 ? -x : x
    if v == 0 {
        return ([0], 0)
    }
    // v = m * 2^e with 2^52 <= m < 2^53 (scaling by 2 is exact).
    var e = 0
    while v >= 9_007_199_254_740_992.0 {
        v = v / 2
        e += 1
    }
    while v < 4_503_599_627_370_496.0 {
        v = v * 2
        e -= 1
    }
    var m = Int(v)
    // Drop trailing zero bits to keep the numbers small.
    while m % 2 == 0 && e < 0 {
        m = m / 2
        e += 1
    }
    // Base 10^9 limbs, least significant first.
    var limbs: [Int] = [m % 1_000_000_000, m / 1_000_000_000 % 1_000_000_000, m / 1_000_000_000_000_000_000]
    let factor = e < 0 ? 5 : 2
    var times = e < 0 ? -e : e
    while times > 0 {
        let step = times >= 13 ? 13 : times
        var mul = 1
        for _ in 0..<step {
            mul *= factor
        }
        times -= step
        var carry = 0
        for i in 0..<limbs.count {
            let p = limbs[i] * mul + carry
            limbs[i] = p % 1_000_000_000
            carry = p / 1_000_000_000
        }
        while carry > 0 {
            limbs.append(carry % 1_000_000_000)
            carry = carry / 1_000_000_000
        }
    }
    var digits: [Int] = []
    var i = limbs.count - 1
    while i >= 0 {
        var chunk: [Int] = []
        var l = limbs[i]
        for _ in 0..<9 {
            chunk.append(l % 10)
            l = l / 10
        }
        var j = 8
        while j >= 0 {
            if !(digits.isEmpty && chunk[j] == 0) {
                digits.append(chunk[j])
            }
            j -= 1
        }
        i -= 1
    }
    if digits.isEmpty {
        digits = [0]
    }
    return (digits, e < 0 ? -e : 0)
}
// The first `keep` digits, rounded half to even by the rest (which may
// carry into a new leading digit).
func __tsRoundDigits(_ digits: [Int], _ keep: Int) -> [Int] {
    if keep >= digits.count {
        return digits
    }
    var out: [Int] = []
    for i in 0..<keep {
        out.append(digits[i])
    }
    let next = digits[keep]
    var rest = false
    var k = keep + 1
    while k < digits.count && !rest {
        rest = digits[k] != 0
        k += 1
    }
    let lastOdd = keep > 0 && digits[keep - 1] % 2 == 1
    if next > 5 || (next == 5 && (rest || lastOdd)) {
        var i = out.count - 1
        var carry = true
        while carry && i >= 0 {
            if out[i] == 9 {
                out[i] = 0
                i -= 1
            } else {
                out[i] += 1
                carry = false
            }
        }
        if carry {
            out.insert(1, at: 0)
        }
    }
    return out
}
func __tsDigitString(_ digits: [Int], from: Int, to: Int) -> String {
    var s = ""
    var i = from
    while i < to {
        s += "\(digits[i])"
        i += 1
    }
    return s
}
// `%.<precision>f` of |x|.
func __tsFixed(_ x: Double, _ precision: Int) -> String {
    let (exact, frac) = __tsExactDecimal(x)
    var digits = exact
    // At least one digit before the point.
    while digits.count <= frac {
        digits.insert(0, at: 0)
    }
    var r: [Int]
    if frac > precision {
        r = __tsRoundDigits(digits, digits.count - (frac - precision))
    } else {
        r = digits
        for _ in 0..<(precision - frac) {
            r.append(0)
        }
    }
    var start = 0
    while start < r.count - precision - 1 && r[start] == 0 {
        start += 1
    }
    var s = __tsDigitString(r, from: start, to: r.count - precision)
    if precision > 0 {
        s += "." + __tsDigitString(r, from: r.count - precision, to: r.count)
    }
    return s
}
// The `precision + 1` significant digits of |x| and its decimal exponent.
func __tsScientificDigits(_ x: Double, _ precision: Int) -> ([Int], Int) {
    let (exact, frac) = __tsExactDecimal(x)
    var start = 0
    while start < exact.count - 1 && exact[start] == 0 {
        start += 1
    }
    var digits: [Int] = []
    for i in start..<exact.count {
        digits.append(exact[i])
    }
    if digits == [0] {
        var zeros: [Int] = []
        for _ in 0...precision {
            zeros.append(0)
        }
        return (zeros, 0)
    }
    var exponent = digits.count - 1 - frac
    var r = __tsRoundDigits(digits, precision + 1)
    if r.count > precision + 1 {
        r.removeLast()
        exponent += 1
    }
    while r.count < precision + 1 {
        r.append(0)
    }
    return (r, exponent)
}
func __tsScientific(_ x: Double, _ precision: Int, _ upper: Bool) -> String {
    let (r, exponent) = __tsScientificDigits(x, precision)
    var s = "\(r[0])"
    if precision > 0 {
        s += "." + __tsDigitString(r, from: 1, to: r.count)
    }
    let ae = exponent < 0 ? -exponent : exponent
    s += (upper ? "E" : "e") + (exponent < 0 ? "-" : "+") + (ae < 10 ? "0" : "") + "\(ae)"
    return s
}
func __tsGeneral(_ x: Double, _ precision: Int, _ upper: Bool, _ alternate: Bool) -> String {
    let p = precision == 0 ? 1 : precision
    let (_, exponent) = __tsScientificDigits(x, p - 1)
    var s: String
    if p > exponent && exponent >= -4 {
        s = __tsFixed(x, p - 1 - exponent)
    } else {
        s = __tsScientific(x, p - 1, upper)
    }
    if alternate {
        return s
    }
    // Drop trailing zeros of the fraction (before any exponent).
    var mantissa = Array(s)
    var tail: [Character] = []
    if let e = mantissa.firstIndex(where: { $0 == "e" || $0 == "E" }) {
        tail = Array(mantissa[e...])
        mantissa = Array(mantissa[..<e])
    }
    if mantissa.contains(".") {
        while mantissa.last == "0" {
            mantissa.removeLast()
        }
        if mantissa.last == "." {
            mantissa.removeLast()
        }
    }
    return String(mantissa) + String(tail)
}
func __tsUnsignedString(_ v: UInt64, _ radix: UInt64, _ upper: Bool) -> String {
    let digits = Array(upper ? "0123456789ABCDEF" : "0123456789abcdef")
    if v == 0 {
        return "0"
    }
    var out: [Character] = []
    var n = v
    while n > 0 {
        out.insert(digits[Int(n % radix)], at: 0)
        n = n / radix
    }
    return String(out)
}
func __tsFormat(_ format: String, _ args: [__FormatArg]) -> String {
    let f = Array(format)
    var out = ""
    var next = 0
    var i = 0
    while i < f.count {
        let c = f[i]
        if c != "%" {
            out.append(c)
            i += 1
            continue
        }
        i += 1
        if i < f.count && f[i] == "%" {
            out += "%"
            i += 1
            continue
        }
        var left = false
        var zero = false
        var plus = false
        var space = false
        var alternate = false
        while i < f.count && (f[i] == "-" || f[i] == "0" || f[i] == "+" || f[i] == " " || f[i] == "#") {
            switch f[i] {
            case "-":
                left = true
            case "0":
                zero = true
            case "+":
                plus = true
            case " ":
                space = true
            default:
                alternate = true
            }
            i += 1
        }
        var width = 0
        while i < f.count, let d = f[i].wholeNumberValue {
            width = width * 10 + d
            i += 1
        }
        var precision = -1
        if i < f.count && f[i] == "." {
            precision = 0
            i += 1
            while i < f.count, let d = f[i].wholeNumberValue {
                precision = precision * 10 + d
                i += 1
            }
        }
        var long = false
        while i < f.count && (f[i] == "l" || f[i] == "h" || f[i] == "q" || f[i] == "z" || f[i] == "j" || f[i] == "t" || f[i] == "L") {
            long = long || f[i] == "l" || f[i] == "q" || f[i] == "z" || f[i] == "j" || f[i] == "t"
            i += 1
        }
        if i >= f.count {
            break
        }
        let conv = f[i]
        i += 1
        var arg = __FormatArg.int(0)
        if next < args.count {
            arg = args[next]
        }
        next += 1
        var intValue = 0
        var doubleValue = 0.0
        var stringValue = ""
        switch arg {
        case .int(let v):
            intValue = v
            doubleValue = Double(v)
            stringValue = "\(v)"
        case .double(let v):
            intValue = v != v || v >= 9.2e18 || v <= -9.2e18 ? 0 : Int(v)
            doubleValue = v
            stringValue = "\(v)"
        case .string(let v):
            stringValue = v
        }
        var sign = ""
        var body = ""
        var numeric = true
        switch conv {
        case "d", "i":
            let v = long ? intValue : Int(Int32(truncatingIfNeeded: intValue))
            body = v < 0 ? __tsUnsignedString(UInt64(truncatingIfNeeded: 0 &- v), 10, false) : "\(v)"
            sign = v < 0 ? "-" : (plus ? "+" : (space ? " " : ""))
            if precision >= 0 {
                while body.count < precision {
                    body = "0" + body
                }
                if precision == 0 && v == 0 {
                    body = ""
                }
            }
        case "u", "x", "X", "o":
            let bits = long ? UInt64(truncatingIfNeeded: intValue) : UInt64(UInt32(truncatingIfNeeded: intValue))
            let radix: UInt64 = conv == "o" ? 8 : (conv == "u" ? 10 : 16)
            body = __tsUnsignedString(bits, radix, conv == "X")
            if precision >= 0 {
                while body.count < precision {
                    body = "0" + body
                }
            }
            if alternate && bits != 0 {
                if conv == "x" {
                    sign = "0x"
                } else if conv == "X" {
                    sign = "0X"
                } else if conv == "o" && !body.hasPrefix("0") {
                    body = "0" + body
                }
            }
        case "f", "F", "e", "E", "g", "G":
            let v = doubleValue
            let negative = v < 0 || (v == 0 && 1 / v < 0)
            sign = negative ? "-" : (plus ? "+" : (space ? " " : ""))
            let upper = conv == "F" || conv == "E" || conv == "G"
            if v != v {
                body = upper ? "NAN" : "nan"
                sign = plus ? "+" : (space ? " " : "")
                zero = false
            } else if v == Double.infinity || v == -Double.infinity {
                body = upper ? "INF" : "inf"
                zero = false
            } else {
                let p = precision < 0 ? 6 : precision
                if conv == "f" || conv == "F" {
                    body = __tsFixed(v, p)
                    if alternate && p == 0 {
                        body += "."
                    }
                } else if conv == "e" || conv == "E" {
                    body = __tsScientific(v, p, upper)
                } else {
                    body = __tsGeneral(v, p, upper, alternate)
                }
            }
        case "@":
            // Foundation gives these no width.
            out += stringValue
            continue
        case "s":
            numeric = false
            body = stringValue
            if precision >= 0 && body.count > precision {
                body = String(Array(body)[..<precision])
            }
        case "c":
            numeric = false
            body = String(Character(Unicode.Scalar(UInt8(truncatingIfNeeded: intValue))))
        default:
            numeric = false
            body = "%" + String(conv)
            next -= 1
        }
        let length = sign.count + body.count
        if length >= width {
            out += sign + body
        } else if left {
            out += sign + body + String(repeating: " ", count: width - length)
        } else if zero && numeric && !(precision >= 0 && conv != "f" && conv != "F" && conv != "e" && conv != "E" && conv != "g" && conv != "G") {
            out += sign + String(repeating: "0", count: width - length) + body
        } else {
            out += String(repeating: " ", count: width - length) + sign + body
        }
    }
    return out
}
"##;

/// Foundation's searches in strings, comparisons and error messages.
const FOUNDATION_TEXT: &str = include_str!("foundation_text.swift");

const FOUNDATION: &str = r#"@_extern(c) func floor(_ x: Double) -> Double
@_extern(c) func ceil(_ x: Double) -> Double
@_extern(c) func round(_ x: Double) -> Double
@_extern(c) func trunc(_ x: Double) -> Double
@_extern(c) func sqrt(_ x: Double) -> Double
// (For WebAssembly they are in `wasm_math.swift`.)
#if !os(WASI)
@_extern(c) func pow(_ x: Double, _ y: Double) -> Double
@_extern(c) func exp(_ x: Double) -> Double
@_extern(c) func log(_ x: Double) -> Double
@_extern(c) func log2(_ x: Double) -> Double
@_extern(c) func log10(_ x: Double) -> Double
@_extern(c) func sin(_ x: Double) -> Double
@_extern(c) func cos(_ x: Double) -> Double
@_extern(c) func tan(_ x: Double) -> Double
@_extern(c) func atan2(_ y: Double, _ x: Double) -> Double
@_extern(c) func hypot(_ x: Double, _ y: Double) -> Double
@_extern(c) func fmod(_ x: Double, _ y: Double) -> Double
#endif
struct CharacterSet: Equatable, Sendable {
    // Which of the sets below, or none (-1).
    let _kind: Int
    // Scalars by their numbers, in order, and other sets.
    var _own: [UInt32] = []
    var _parts: [CharacterSet] = []
    var _inverted = false
    init() {
        _kind = -1
    }
    init(_kind: Int) {
        self._kind = _kind
    }
    static func __fromArrayLiteral(_ all: [Unicode.Scalar]) -> CharacterSet {
        var out = CharacterSet()
        for u in all {
            out.insert(u)
        }
        return out
    }
    init(charactersIn string: String) {
        _kind = -1
        insert(charactersIn: string)
    }
    init(charactersIn range: ClosedRange<Unicode.Scalar>) {
        _kind = -1
        _own = Array(range.lowerBound.value...range.upperBound.value)
    }
    static var whitespaces: CharacterSet {
        return CharacterSet(_kind: 0)
    }
    static var whitespacesAndNewlines: CharacterSet {
        return CharacterSet(_kind: 1)
    }
    static var newlines: CharacterSet {
        return CharacterSet(_kind: 2)
    }
    static var decimalDigits: CharacterSet {
        return CharacterSet(_kind: 3)
    }
    static var letters: CharacterSet {
        return CharacterSet(_kind: 4)
    }
    static var alphanumerics: CharacterSet {
        return CharacterSet(_kind: 5)
    }
    static var punctuationCharacters: CharacterSet {
        return CharacterSet(_kind: 6)
    }
    static var uppercaseLetters: CharacterSet {
        return CharacterSet(_kind: 7)
    }
    static var lowercaseLetters: CharacterSet {
        return CharacterSet(_kind: 8)
    }
    static var urlUserAllowed: CharacterSet {
        return __url("!$&'()*+,-.;=_~")
    }
    static var urlPasswordAllowed: CharacterSet {
        return __url("!$&'()*+,-.;=_~")
    }
    static var urlHostAllowed: CharacterSet {
        return __url("!$&'()*+,-.:;=[]_~")
    }
    static var urlPathAllowed: CharacterSet {
        return __url("!$&'()*+,-./:=@_~")
    }
    static var urlQueryAllowed: CharacterSet {
        return __url("!$&'()*+,-./:;=?@_~")
    }
    static var urlFragmentAllowed: CharacterSet {
        return __url("!$&'()*+,-./:;=?@_~")
    }
    static func __url(_ marks: String) -> CharacterSet {
        return CharacterSet(
            charactersIn: marks + "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
    }
    var inverted: CharacterSet {
        var out = CharacterSet()
        out._parts = [self]
        out._inverted = true
        return out
    }
    func union(_ other: CharacterSet) -> CharacterSet {
        var out = CharacterSet()
        out._parts = [self, other]
        return out
    }
    func intersection(_ other: CharacterSet) -> CharacterSet {
        return inverted.union(other.inverted).inverted
    }
    func subtracting(_ other: CharacterSet) -> CharacterSet {
        return inverted.union(other).inverted
    }
    mutating func formUnion(_ other: CharacterSet) {
        self = union(other)
    }
    mutating func insert(charactersIn string: String) {
        if _inverted || _kind != -1 {
            self = union(CharacterSet(charactersIn: string))
            return
        }
        for u in string.unicodeScalars {
            var k = _own.count
            while k > 0 && _own[k - 1] > u.value {
                k -= 1
            }
            if k == 0 || _own[k - 1] != u.value {
                _own.insert(u.value, at: k)
            }
        }
    }
    mutating func insert(_ scalar: Unicode.Scalar) {
        insert(charactersIn: String(Character(scalar)))
    }
    mutating func remove(_ scalar: Unicode.Scalar) {
        remove(charactersIn: String(Character(scalar)))
    }
    mutating func formIntersection(_ other: CharacterSet) {
        self = intersection(other)
    }
    mutating func invert() {
        self = inverted
    }
    mutating func remove(charactersIn string: String) {
        self = subtracting(CharacterSet(charactersIn: string))
    }
    func contains(_ scalar: Unicode.Scalar) -> Bool {
        return __has(Character(scalar))
    }
    func __has(_ c: Character) -> Bool {
        switch _kind {
        case 0:
            return c.isWhitespace && !c.isNewline
        case 1:
            return c.isWhitespace
        case 2:
            return c.isNewline
        case 3:
            return c.wholeNumberValue != nil
        case 4:
            return c.isLetter
        case 5:
            return c.isLetter || c.isNumber
        case 6:
            return c.isPunctuation
        case 7:
            return c.isUppercase
        case 8:
            return c.isLowercase
        default:
            break
        }
        var all = true
        for u in c.unicodeScalars {
            var found = false
            var low = 0
            var high = _own.count
            while low < high && !found {
                let middle = (low + high) / 2
                if _own[middle] == u.value {
                    found = true
                } else if _own[middle] < u.value {
                    low = middle + 1
                } else {
                    high = middle
                }
            }
            all = all && found
        }
        for part in _parts {
            all = all || part.__has(c)
        }
        return all != _inverted
    }
}
// `capitalized`: each word's first character uppercased and the rest
// lowercased, words being separated by whitespace.
func __tsStrCapitalized(_ s: String) -> String {
    var out = ""
    var start = true
    for c in s {
        if c == " " || c == "\t" || c == "\n" || c == "\r" {
            out.append(c)
            start = true
        } else if start {
            out += __Text_uppercased(String(c))
            start = false
        } else {
            out += __Text_lowercased(String(c))
        }
    }
    return out
}
func __tsStrTrimming(_ s: String, in set: CharacterSet) -> String {
    var from = 0
    var to = _tsStrCount(s)
    while from < to && set.__has(_tsCharacterAt(s, from)) {
        from = _tsGraphemeEnd(s, from)
    }
    while to > from {
        let last = _tsGraphemeStart(s, to)
        if !set.__has(_tsCharacterAt(s, last)) {
            break
        }
        to = last
    }
    return _tsSubstring(s, from, to)
}
func __tsStrReplacingOccurrences(_ s: String, of target: String, with replacement: String) -> String {
    return __tsStrReplacing(s, target, with: replacement)
}
func __tsStrComponents(_ s: String, separatedBy separator: String) -> [String] {
    let cs = Array(s)
    let ts = Array(separator)
    if ts.isEmpty {
        return [s]
    }
    var out: [String] = []
    var current = ""
    var i = 0
    while i < cs.count {
        if __tsStrMatches(cs, i, ts) {
            out.append(current)
            current = ""
            i += ts.count
        } else {
            current.append(cs[i])
            i += 1
        }
    }
    out.append(current)
    return out
}
func __tsStrComponentsSet(_ s: String, separatedBy separators: CharacterSet) -> [String] {
    var out: [String] = []
    var current = ""
    for c in s {
        if separators.__has(c) {
            out.append(current)
            current = ""
            if c == "\r\n" {
                // (Both of its scalars end a part.)
                out.append(current)
            }
        } else {
            current.append(c)
        }
    }
    out.append(current)
    return out
}
extension String {
    func components(separatedBy separators: CharacterSet) -> [String] {
        return __tsStrComponentsSet(self, separatedBy: separators)
    }
}
struct __FoundationError: Error {
    let path: String
}
func __tsContentsOfFile(_ path: String) throws -> String {
    guard let s = __tsReadFile(path), let text = __tsValidUTF8(s.utf8) else {
        throw __FoundationError(path: path)
    }
    return text
}
func __tsWriteString(_ s: String, _ path: String) throws {
    if !__tsWriteFile(path, s) {
        throw __FoundationError(path: path)
    }
}
typealias TimeInterval = Double
struct Date: Comparable, Hashable, CustomStringConvertible, Sendable {
    let timeIntervalSinceReferenceDate: Double
    init() {
        timeIntervalSinceReferenceDate = Double(__tsWallNanos()) / 1_000_000_000 - 978_307_200
    }
    init(timeIntervalSinceReferenceDate: Double) {
        self.timeIntervalSinceReferenceDate = timeIntervalSinceReferenceDate
    }
    init(timeIntervalSince1970: Double) {
        timeIntervalSinceReferenceDate = timeIntervalSince1970 - 978_307_200
    }
    init(timeIntervalSinceNow: Double) {
        self.init(timeInterval: timeIntervalSinceNow, since: Date())
    }
    init(timeInterval: Double, since date: Date) {
        timeIntervalSinceReferenceDate = date.timeIntervalSinceReferenceDate + timeInterval
    }
    static var now: Date { Date() }
    static var distantPast: Date { Date(timeIntervalSinceReferenceDate: -63_114_076_800) }
    static var distantFuture: Date { Date(timeIntervalSinceReferenceDate: 63_113_904_000) }
    static var timeIntervalBetween1970AndReferenceDate: Double { 978_307_200 }
    static var timeIntervalSinceReferenceDate: Double { Date().timeIntervalSinceReferenceDate }
    var timeIntervalSince1970: Double {
        return timeIntervalSinceReferenceDate + 978_307_200
    }
    var timeIntervalSinceNow: Double {
        return timeIntervalSince(Date())
    }
    func timeIntervalSince(_ date: Date) -> Double {
        return timeIntervalSinceReferenceDate - date.timeIntervalSinceReferenceDate
    }
    func addingTimeInterval(_ interval: Double) -> Date {
        return Date(timeInterval: interval, since: self)
    }
    mutating func addTimeInterval(_ interval: Double) {
        self = addingTimeInterval(interval)
    }
    func distance(to other: Date) -> Double {
        return other.timeIntervalSince(self)
    }
    func advanced(by n: Double) -> Date {
        return addingTimeInterval(n)
    }
    static func __add(_ a: inout Date, _ b: Double) {
        a = a + b
    }
    static func __subtract(_ a: inout Date, _ b: Double) {
        a = a - b
    }
    static func + (a: Date, b: Double) -> Date {
        return a.addingTimeInterval(b)
    }
    static func - (a: Date, b: Double) -> Date {
        return a.addingTimeInterval(-b)
    }
    static func < (a: Date, b: Date) -> Bool {
        return a.timeIntervalSinceReferenceDate < b.timeIntervalSinceReferenceDate
    }
    var description: String {
        return __text(" ", " +0000")
    }
    func ISO8601Format() -> String {
        return __text("T", "Z")
    }
    func __text(_ between: String, _ end: String) -> String {
        var seconds = Int(timeIntervalSince1970)
        if Double(seconds) > timeIntervalSince1970 {
            seconds -= 1
        }
        var days = seconds / 86400
        var rest = seconds % 86400
        if rest < 0 {
            days -= 1
            rest += 86400
        }
        // Days to a civil date (Howard Hinnant's algorithm).
        let z = days + 719468
        let era = (z >= 0 ? z : z - 146096) / 146097
        let doe = z - era * 146097
        let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
        let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
        let mp = (5 * doy + 2) / 153
        let day = doy - (153 * mp + 2) / 5 + 1
        let month = mp < 10 ? mp + 3 : mp - 9
        let year = yoe + era * 400 + (month <= 2 ? 1 : 0)
        let digits = "\(year)"
        let zeros = String(repeating: "0", count: year < 0 ? 0 : max(0, 4 - digits.count))
        let date = "\(zeros)\(digits)-\(__tsTwoDigits(month))-\(__tsTwoDigits(day))"
        let time = "\(__tsTwoDigits(rest / 3600)):\(__tsTwoDigits(rest / 60 % 60)):\(__tsTwoDigits(rest % 60))"
        return date + between + time + end
    }
}
// The date in `2024-02-29T12:30:00Z`, or with an offset such as `+02:00`.
func __tsParseDate(_ text: String) -> Date? {
    let all = Array(text.utf8)
    func number(_ from: Int, _ count: Int) -> Int? {
        if from + count > all.count {
            return nil
        }
        var n = 0
        for i in from..<from + count {
            let d = Int(all[i]) - 48
            if d < 0 || d > 9 {
                return nil
            }
            n = n * 10 + d
        }
        return n
    }
    if all.count < 20 || all[4] != 45 || all[7] != 45 || all[10] != 84 || all[13] != 58 || all[16] != 58 {
        return nil
    }
    guard let year = number(0, 4), let month = number(5, 2), let day = number(8, 2), let hour = number(11, 2),
        let minute = number(14, 2), let second = number(17, 2)
    else {
        return nil
    }
    var offset = 0
    if all[19] == 43 || all[19] == 45 {
        let colon = all.count == 25 && all[22] == 58
        guard colon || all.count == 24, let h = number(20, 2), let m = number(colon ? 23 : 22, 2) else {
            return nil
        }
        offset = (h * 60 + m) * (all[19] == 43 ? 60 : -60)
    } else if all[19] != 90 || all.count != 20 {
        return nil
    }
    if month < 1 || month > 12 || day < 1 || day > 31 || hour > 23 || minute > 59 || second > 59 {
        return nil
    }
    let y = month <= 2 ? year - 1 : year
    let era = (y >= 0 ? y : y - 399) / 400
    let yoe = y - era * 400
    let doy = (153 * (month > 2 ? month - 3 : month + 9) + 2) / 5 + day - 1
    let days = era * 146097 + yoe * 365 + yoe / 4 - yoe / 100 + doy - 719468
    return Date(timeIntervalSince1970: Double(days * 86400 + hour * 3600 + minute * 60 + second - offset))
}
@_extern(c) func getenv(_ name: UnsafePointer<Int8>) -> UnsafePointer<Int8>?
@_extern(c) func getpid() -> Int32
#if os(WASI)
func __tsCSysconf(_ name: Int32) -> Int { 1 }
#else
@_extern(c, "sysconf") func __tsCSysconf(_ name: Int32) -> Int
#endif
@_extern(c, "exit") func __tsExit(_ status: Int32)
var EXIT_SUCCESS: Int32 { return 0 }
var EXIT_FAILURE: Int32 { return 1 }
func exit(_ status: Int32) -> Never {
    __tsExit(status)
    fatalError()
}
// The variables of the environment, by name. (A dictionary in Foundation.)
struct __Environment {
    subscript(name: String) -> String? {
        let bytes = Array(name.utf8)
        let copy = UnsafeMutablePointer<Int8>.allocate(capacity: bytes.count + 1)
        for i in 0..<bytes.count {
            copy[i] = Int8(bitPattern: bytes[i])
        }
        copy[bytes.count] = 0
        defer {
            copy.deallocate()
        }
        guard let p = getenv(copy) else {
            return nil
        }
        var text: [UInt8] = []
        var i = 0
        while p[i] != 0 {
            text.append(UInt8(bitPattern: p[i]))
            i += 1
        }
        return String(decoding: text, as: UTF8.self)
    }
    subscript(name: String, default value: String) -> String {
        return self[name] ?? value
    }
}
func NSTemporaryDirectory() -> String {
    let path = __Environment()["TMPDIR"] ?? "/tmp"
    return path.hasSuffix("/") ? path : path + "/"
}
struct ProcessInfo {
    static var processInfo: ProcessInfo {
        return ProcessInfo()
    }
    var arguments: [String] {
        return CommandLine.arguments
    }
    var environment: __Environment {
        return __Environment()
    }
    var processName: String {
        return String(arguments[0].split(separator: "/").last ?? "")
    }
    var processIdentifier: Int32 {
        return getpid()
    }
    var activeProcessorCount: Int {
        #if os(macOS)
        return max(__tsCSysconf(58), 1)
        #else
        return max(__tsCSysconf(84), 1)
        #endif
    }
    var processorCount: Int {
        return activeProcessorCount
    }
    var systemUptime: Double {
        return Double(__tsMonotonicNanos()) / 1e9
    }
}
final class NSLock {
    var _held = false
    var name: String? = nil
    init() {}
    func lock() {
        __tsLockWhen(self, { !self._held })
        _held = true
        __tsCoUnlock(self)
    }
    func `try`() -> Bool {
        __tsCoLock(self)
        let free = !_held
        _held = true
        __tsCoUnlock(self)
        return free
    }
    func lock(before limit: Date) -> Bool {
        while !self.try() {
            if limit.timeIntervalSinceNow <= 0 {
                return false
            }
            __tsSpin(1_000_000)
        }
        return true
    }
    func unlock() {
        __tsCoLock(self)
        _held = false
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func withLock<R>(_ body: () throws -> R) rethrows -> R {
        lock()
        defer {
            unlock()
        }
        return try body()
    }
}
func __tsTwoDigits(_ n: Int) -> String {
    return n < 10 ? "0\(n)" : "\(n)"
}
"#;

/// `Codable`, its containers and the JSON behind them, for programs that name
/// one of `codable::NAMES`.
const JSON: &str = include_str!("codable.swift");

/// Foundation's `Data`.
const FOUNDATION_DATA: &str = include_str!("data.swift");
const DATA_COLLECTION: &str = include_str!("data_collection.swift");
const DATA_BUFFERS: &str = include_str!("data_buffers.swift");

/// Foundation's types for dates and for decimal numbers.
const MIRROR: &str = include_str!("mirror.swift");
const REGEX: &str = include_str!("regex.swift");
/// Key paths that do not say what type they lead to, and what sorts by key
/// paths (for programs that import Foundation).
const KEY_PATHS: &str = include_str!("key_paths.swift");
const COMPARATORS: &str = include_str!("comparators.swift");
const REGEX_BUILDER: &str = include_str!("regex_builder.swift");
const DATES: &str = include_str!("dates.swift");
const URLS: &str = include_str!("urls.swift");
const URLS_JSON: &str = include_str!("urls_json.swift");
const FILES_URLS: &str = include_str!("files_urls.swift");
const DECIMALS: &str = include_str!("decimals.swift");
const DECIMALS_JSON: &str = include_str!("decimals_json.swift");

/// Foundation's JSON coders.
const FOUNDATION_JSON: &str = r#"class JSONEncoder {
    struct OutputFormatting: OptionSet {
        let rawValue: Int
        static let prettyPrinted = JSONEncoder.OutputFormatting(rawValue: 1)
        static let sortedKeys = JSONEncoder.OutputFormatting(rawValue: 2)
        static let withoutEscapingSlashes = JSONEncoder.OutputFormatting(rawValue: 8)
    }
    enum KeyEncodingStrategy {
        case useDefaultKeys, convertToSnakeCase
    }
    enum DateEncodingStrategy {
        case deferredToDate, secondsSince1970, millisecondsSince1970, iso8601
        var __way: Int {
            switch self {
            case .deferredToDate: return 0
            case .secondsSince1970: return 1
            case .millisecondsSince1970: return 2
            case .iso8601: return 3
            }
        }
    }
    var dateEncodingStrategy = JSONEncoder.DateEncodingStrategy.deferredToDate
    var outputFormatting = JSONEncoder.OutputFormatting(rawValue: 0)
    var keyEncodingStrategy = JSONEncoder.KeyEncodingStrategy.useDefaultKeys
    init() {}
    func encode<T: Encodable>(_ value: T) throws -> Data {
        let top = __JSONNode(
            nil, nil, snakeCase: keyEncodingStrategy == .convertToSnakeCase, dates: dateEncodingStrategy.__way)
        try value.encode(to: top)
        return Data(Array(try __jsonText(top, value, outputFormatting.rawValue).utf8))
    }
}
class JSONDecoder {
    enum KeyDecodingStrategy {
        case useDefaultKeys, convertFromSnakeCase
    }
    enum DateDecodingStrategy {
        case deferredToDate, secondsSince1970, millisecondsSince1970, iso8601
        var __way: Int {
            switch self {
            case .deferredToDate: return 0
            case .secondsSince1970: return 1
            case .millisecondsSince1970: return 2
            case .iso8601: return 3
            }
        }
    }
    var dateDecodingStrategy = JSONDecoder.DateDecodingStrategy.deferredToDate
    var keyDecodingStrategy = JSONDecoder.KeyDecodingStrategy.useDefaultKeys
    init() {}
    func decode<T: Decodable>(_ type: T.Type, from data: Data) throws -> T {
        let value = try __jsonParse(__tsStringDecoding(data))
        return try T(
            from: __JSONReader(
                value, nil, nil, camelCase: keyDecodingStrategy == .convertFromSnakeCase, dates: dateDecodingStrategy.__way))
    }
}
extension Date: Encodable, Decodable {
    init(from decoder: any Decoder) throws {
        let way = __jsonReader(decoder).dates
        if way == 3 {
            guard let d = __tsParseDate(try String(from: decoder)) else {
                throw DecodingError.dataCorrupted(
                    DecodingError.Context(
                        codingPath: decoder.codingPath, debugDescription: "Expected date string to be ISO8601-formatted."))
            }
            self = d
            return
        }
        let n = try Double(from: decoder)
        self = way == 0
            ? Date(timeIntervalSinceReferenceDate: n) : Date(timeIntervalSince1970: way == 1 ? n : n / 1000)
    }
    func encode(to encoder: any Encoder) throws {
        switch __jsonNode(encoder).dates {
        case 1:
            try timeIntervalSince1970.encode(to: encoder)
        case 2:
            try (timeIntervalSince1970 * 1000).encode(to: encoder)
        case 3:
            try ISO8601Format().encode(to: encoder)
        default:
            try timeIntervalSinceReferenceDate.encode(to: encoder)
        }
    }
}
extension Data: Encodable, Decodable {
    init(from decoder: any Decoder) throws {
        guard let data = Data(base64Encoded: try String(from: decoder)) else {
            throw DecodingError.dataCorrupted(
                DecodingError.Context(
                    codingPath: decoder.codingPath, debugDescription: "Encountered Data is not valid Base64."))
        }
        self = data
    }
    func encode(to encoder: any Encoder) throws {
        try base64EncodedString().encode(to: encoder)
    }
}
extension UUID: Encodable, Decodable {
    init(from decoder: any Decoder) throws {
        guard let id = UUID(uuidString: try String(from: decoder)) else {
            throw DecodingError.dataCorrupted(
                DecodingError.Context(
                    codingPath: decoder.codingPath, debugDescription: "Attempted to decode UUID from invalid UUID string."))
        }
        self = id
    }
    func encode(to encoder: any Encoder) throws {
        try uuidString.encode(to: encoder)
    }
}
"#;

fn item_name(item: &Item) -> Option<&str> {
    match item {
        Item::Struct(s) => Some(&s.name),
        Item::Enum(e) => Some(&e.name),
        Item::Func(f) => Some(&f.name),
        _ => None,
    }
}

/// The names of the types, functions and protocols of `items`.
fn declared_names(items: &[Item]) -> std::collections::HashSet<String> {
    let name = |i: &Item| match i {
        Item::Protocol(p) => Some(p.name.clone()),
        _ => item_name(i).map(str::to_string),
    };
    items.iter().filter_map(name).collect()
}

/// Where the library's source positions start, past any program's, so
/// that its declarations can be told apart (see [`is_library`]).
const LIBRARY_BASE: usize = usize::MAX / 2;

/// Swift's `_Volatile` module: memory-mapped hardware registers, for
/// firmware (the C backend; other backends have no physical addresses).
const VOLATILE: &str = r#"struct VolatileMappedRegister<Pointee> {
    let _rawAddress: UInt
    init(unsafeBitPattern: UInt) {
        _rawAddress = unsafeBitPattern
    }
    func load() -> Pointee {
        return __tsVolatileLoad(_rawAddress)
    }
    func store(_ value: Pointee) {
        __tsVolatileStore(_rawAddress, value)
    }
}
"#;

/// `import Synchronization`: a value only one thread uses at a time.
/// `m.withLock { v in ... }` becomes `__tsWithLock(m) { v in ... }`, in whose
/// closure `v` stands for the value in the mutex (`Checker::with_lock`).
const SYNCHRONIZATION: &str = r#"
final class Mutex<Value> {
    var __lock = 0
    var __value: Value
    init(_ initialValue: Value) {
        __value = initialValue
    }
}
func __tsWithLock<Value, R>(_ mutex: Mutex<Value>, _ body: (Mutex<Value>) throws -> R) rethrows -> R {
    __tsMutexLock(mutex)
    defer {
        __tsMutexUnlock(mutex)
    }
    return try body(mutex)
}
struct AtomicLoadOrdering {
    static var relaxed: AtomicLoadOrdering { AtomicLoadOrdering() }
    static var acquiring: AtomicLoadOrdering { AtomicLoadOrdering() }
    static var sequentiallyConsistent: AtomicLoadOrdering { AtomicLoadOrdering() }
}
struct AtomicStoreOrdering {
    static var relaxed: AtomicStoreOrdering { AtomicStoreOrdering() }
    static var releasing: AtomicStoreOrdering { AtomicStoreOrdering() }
    static var sequentiallyConsistent: AtomicStoreOrdering { AtomicStoreOrdering() }
}
struct AtomicUpdateOrdering {
    static var relaxed: AtomicUpdateOrdering { AtomicUpdateOrdering() }
    static var acquiring: AtomicUpdateOrdering { AtomicUpdateOrdering() }
    static var releasing: AtomicUpdateOrdering { AtomicUpdateOrdering() }
    static var acquiringAndReleasing: AtomicUpdateOrdering { AtomicUpdateOrdering() }
    static var sequentiallyConsistent: AtomicUpdateOrdering { AtomicUpdateOrdering() }
}
// (A mutex does more than any ordering asks for.)
final class Atomic<Value> {
    let __mutex: Mutex<Value>
    init(_ initialValue: Value) {
        __mutex = Mutex<Value>(initialValue)
    }
    func __change(_ to: (Value) -> Value) -> (oldValue: Value, newValue: Value) {
        return __mutex.withLock { v in
            let old = v
            v = to(old)
            return (oldValue: old, newValue: v)
        }
    }
    func load(ordering: AtomicLoadOrdering) -> Value {
        return __mutex.withLock { v in v }
    }
    func store(_ desired: Value, ordering: AtomicStoreOrdering) {
        __mutex.withLock { v in v = desired }
    }
    func exchange(_ desired: Value, ordering: AtomicUpdateOrdering) -> Value {
        return __change { _ in desired }.oldValue
    }
}
extension Atomic where Value: Equatable {
    func compareExchange(
        expected: Value, desired: Value, ordering: AtomicUpdateOrdering
    ) -> (exchanged: Bool, original: Value) {
        let old = __change { $0 == expected ? desired : $0 }.oldValue
        return (exchanged: old == expected, original: old)
    }
    func compareExchange(
        expected: Value, desired: Value, successOrdering: AtomicUpdateOrdering, failureOrdering: AtomicLoadOrdering
    ) -> (exchanged: Bool, original: Value) {
        return compareExchange(expected: expected, desired: desired, ordering: successOrdering)
    }
    func weakCompareExchange(
        expected: Value, desired: Value, ordering: AtomicUpdateOrdering
    ) -> (exchanged: Bool, original: Value) {
        return compareExchange(expected: expected, desired: desired, ordering: ordering)
    }
    func weakCompareExchange(
        expected: Value, desired: Value, successOrdering: AtomicUpdateOrdering, failureOrdering: AtomicLoadOrdering
    ) -> (exchanged: Bool, original: Value) {
        return compareExchange(expected: expected, desired: desired, ordering: successOrdering)
    }
}
extension Atomic where Value: FixedWidthInteger {
    @discardableResult
    func wrappingAdd(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 &+ x }
    }
    @discardableResult
    func wrappingSubtract(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 &- x }
    }
    @discardableResult
    func add(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 + x }
    }
    @discardableResult
    func subtract(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 - x }
    }
    @discardableResult
    func min(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 < x ? $0 : x }
    }
    @discardableResult
    func max(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 > x ? $0 : x }
    }
    @discardableResult
    func bitwiseAnd(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 & x }
    }
    @discardableResult
    func bitwiseOr(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 | x }
    }
    @discardableResult
    func bitwiseXor(_ x: Value, ordering: AtomicUpdateOrdering) -> (oldValue: Value, newValue: Value) {
        return __change { $0 ^ x }
    }
}
extension Atomic where Value == Bool {
    @discardableResult
    func logicalAnd(_ x: Bool, ordering: AtomicUpdateOrdering) -> (oldValue: Bool, newValue: Bool) {
        return __change { $0 && x }
    }
    @discardableResult
    func logicalOr(_ x: Bool, ordering: AtomicUpdateOrdering) -> (oldValue: Bool, newValue: Bool) {
        return __change { $0 || x }
    }
    @discardableResult
    func logicalXor(_ x: Bool, ordering: AtomicUpdateOrdering) -> (oldValue: Bool, newValue: Bool) {
        return __change { $0 != x }
    }
}
"#;

/// Whether a declaration at `span` is part of the library.
pub fn is_library(span: crate::diag::Span) -> bool {
    span.start >= LIBRARY_BASE
}

/// Appends the standard library's declarations the program does not
/// declare itself (and Foundation's, when it imports Foundation).
pub(super) fn add_prelude(program: &mut Program, foundation: bool) {
    let imports = |m: &str| program.imports.iter().any(|i| i == m);
    let (volatile, synchronization) = (imports("_Volatile"), imports("Synchronization"));
    let own = declared_names(&program.items);
    let mut sources = vec![PRELUDE, MEMBERS, LITERALS];
    if foundation {
        sources.extend([FOUNDATION, FOUNDATION_TEXT, FORMAT, FOUNDATION_DATA]);
    }
    // (Not next to types of the program with one of the names.)
    let free = |names: &[&str]| foundation && !names.iter().any(|n| own.contains(*n));
    let decimals = program.decimals && free(&super::more::DECIMAL_NAMES) && free(&super::more::DATE_NAMES);
    if decimals || program.dates && free(&super::more::DATE_NAMES) {
        sources.push(DATES);
    }
    if decimals {
        sources.push(DECIMALS);
    }
    let urls = program.urls && free(&super::more::URL_NAMES);
    if urls {
        sources.push(URLS);
    }
    if uses_codable(program) {
        sources.push(JSON);
        if foundation {
            sources.push(FOUNDATION_JSON);
        }
        if decimals {
            sources.push(DECIMALS_JSON);
        }
        if urls {
            sources.push(URLS_JSON);
        }
    }
    if uses_collections(program) {
        sources.push(COLLECTIONS);
        if program.more_collections {
            sources.push(MORE_COLLECTIONS);
        }
        if program.buffers {
            sources.push(BUFFERS);
        }
        if foundation {
            sources.push(DATA_COLLECTION);
        }
        if foundation && program.buffers {
            sources.push(DATA_BUFFERS);
        }
    }
    let integers = &super::constraints::NUMBER_PROTOCOLS[3..];
    let numbers = extends(program, integers) && !super::constraints::NUMBER_PROTOCOLS.iter().any(|p| own.contains(*p));
    let strides = numbers || conforms_to(program, &["Strideable"]) && !own.contains("Strideable");
    let vectors = program.extras.contains(&"simd");
    if decimals || strides || vectors || conforms_to(program, &["AdditiveArithmetic", "Numeric", "SignedNumeric"]) {
        sources.push(ARITHMETIC);
    }
    if strides {
        sources.push(STRIDEABLE);
    }
    if numbers {
        sources.push(NUMBERS);
    }
    if program.more {
        sources.push(MORE);
    }
    if program.regex && !super::more::REGEX_NAMES.iter().any(|n| own.contains(*n)) {
        sources.push(REGEX);
        if program.regex_builder {
            sources.push(REGEX_BUILDER);
        }
    }
    if program.mirrors && !own.contains("Mirror") && !own.contains("CustomReflectable") {
        sources.push(MIRROR);
    }
    if program.key_paths && !super::more::KEY_PATH_NAMES.iter().any(|n| own.contains(*n)) {
        sources.push(KEY_PATHS);
        if foundation {
            sources.push(COMPARATORS);
        }
    }
    let threads = foundation && program.threads;
    if threads || program.dispatch && (foundation || imports("Dispatch")) {
        sources.push(DISPATCH);
    }
    if threads {
        sources.push(THREADS);
    }
    sources.extend(super::extras::sources(&program.extras, foundation, &own));
    if urls && super::extras::has_files(&program.extras, &own) {
        sources.push(FILES_URLS);
    }
    if volatile {
        sources.push(VOLATILE);
    }
    if synchronization {
        sources.push(SYNCHRONIZATION);
    }
    for src in sources {
        add_library(program, &own, src);
    }
}

/// Whether `program` extends or refines one of `protocols`.
fn extends(program: &Program, protocols: &[&str]) -> bool {
    program.items.iter().any(|i| match i {
        Item::Extension(e) => protocols.contains(&e.target.as_str()),
        Item::Protocol(p) => p.parents.iter().any(|c| protocols.contains(&c.0.as_str())),
        _ => false,
    })
}

/// Whether a type of `program` conforms to one of `protocols`, or an
/// extension or another protocol is about one.
fn conforms_to(program: &Program, protocols: &[&str]) -> bool {
    let named = |all: &[(String, crate::diag::Span)]| all.iter().any(|c| protocols.contains(&c.0.as_str()));
    program.items.iter().any(|i| match i {
        Item::Struct(s) => named(&s.conforms),
        Item::Enum(e) => named(&e.conforms),
        Item::Extension(e) => named(&e.conforms) || protocols.contains(&e.target.as_str()),
        Item::Protocol(p) => named(&p.parents),
        _ => false,
    })
}

/// Whether `program` uses the library's `Codable`, and nothing of its own with
/// such a name.
pub(super) fn uses_codable(program: &Program) -> bool {
    let own = declared_names(&program.items);
    program.codable && !super::codable::NAMES.iter().any(|n| own.contains(*n))
}

/// Parses source text that the compiler wrote, with positions like the
/// library's.
pub(super) fn parse_generated(program: &mut Program, src: &str) -> Program {
    let mut tokens = crate::lexer::lex(src).expect("generated code lexes");
    for t in &mut tokens {
        t.span.start += LIBRARY_BASE + program.library_len;
        t.span.end += LIBRARY_BASE + program.library_len;
    }
    program.library_len += src.len() + 1;
    crate::parser::parse(tokens).expect("generated code parses")
}

/// Whether `program` uses the library's `Collection`, and not one of its own.
fn uses_collections(program: &Program) -> bool {
    let own = |i: &Item| matches!(i, Item::Protocol(p) if p.name == "Collection" || p.name == "Sequence");
    program.collections && !program.items.iter().any(own)
}

/// `Collection` and what refines it, if `program` uses them and does not
/// declare such protocols itself.
pub(super) fn collection_protocols(program: &Program) -> Vec<Item> {
    let own = |i: &Item| matches!(i, Item::Protocol(p) if super::COLLECTIONS.contains(&p.name.as_str()));
    if !uses_collections(program) || program.items.iter().any(own) {
        return Vec::new();
    }
    let mut tokens = crate::lexer::lex(COLLECTIONS).expect("the standard library lexes");
    for t in &mut tokens {
        t.span.start += LIBRARY_BASE;
        t.span.end += LIBRARY_BASE;
    }
    let items = crate::parser::parse(tokens).expect("the standard library parses").items;
    items.into_iter().filter(|i| matches!(i, Item::Protocol(_))).collect()
}

/// Appends the declarations of library source `src` that the program does
/// not declare itself (`own`), with positions past the program's.
pub(super) fn add_library(program: &mut Program, own: &std::collections::HashSet<String>, src: &str) {
    let mut tokens = crate::lexer::lex(src).expect("the standard library lexes");
    for t in &mut tokens {
        t.span.start += LIBRARY_BASE + program.library_len;
        t.span.end += LIBRARY_BASE + program.library_len;
    }
    program.library_len += src.len() + 1;
    let tokens = crate::conditional::resolve(tokens, &program.conditions, &[]).expect("the library's conditions");
    let lib = crate::parser::parse(tokens).expect("the standard library parses");
    program.unchecked_sendable.extend(lib.unchecked_sendable);
    program.class_members.extend(lib.class_members);
    // Its computed global variables join those of the program.
    let mut items = lib.items;
    let globals = |i: &Item| matches!(i, Item::Enum(e) if e.name == FILE_GLOBALS);
    if let Some(k) = items.iter().position(globals)
        && let Some(Item::Enum(all)) = program.items.iter_mut().find(|i| globals(i))
        && let Item::Enum(more) = items.remove(k)
    {
        let new = |f: &FuncDecl| !all.methods.iter().any(|m| m.name == f.name);
        let methods: Vec<FuncDecl> = more.methods.into_iter().filter(new).collect();
        all.methods.extend(methods);
    }
    // Protocols the program declares, and those that refine them.
    let mut replaced = std::collections::HashSet::new();
    program.items.extend(items.into_iter().filter(|i| match i {
        Item::Protocol(p) => {
            let gone = own.contains(&p.name) || p.parents.iter().any(|(n, _)| replaced.contains(n));
            if gone {
                replaced.insert(p.name.clone());
            }
            !gone
        }
        Item::Extension(e) => {
            let gone = |p: &(String, crate::diag::Span)| replaced.contains(&p.0);
            // (`own` can hold parts of the library that are there already.)
            !replaced.contains(&e.target)
                && !(e.target == "Data" && own.contains("Data"))
                && (e.conforms.is_empty() || !e.conforms.iter().all(gone))
        }
        _ => item_name(i).is_none_or(|n| !own.contains(n.split('.').next().unwrap_or(n))),
    }));
}

/// The library's sources, each under a line `// === <name> ===`, for the
/// self-hosted compiler (`tinyswift library-source`). `lowering` and `runtime` (tinyIR) are the
/// runtime of the code that compiler makes, `testRunner` starts the main
/// file of a test run, and `names` lists `library_names`.
pub(super) fn sources() -> String {
    let mut names: Vec<_> = library_names().iter().map(|(n, func)| format!("{n} {func}")).collect();
    names.sort();
    let sections = [
        ("prelude", PRELUDE),
        ("members", MEMBERS),
        ("literals", LITERALS),
        ("arithmetic", ARITHMETIC),
        ("strideable", STRIDEABLE),
        ("numberProtocols", NUMBERS),
        ("dispatch", DISPATCH),
        ("threads", THREADS),
        ("collections", COLLECTIONS),
        ("more", MORE),
        ("moreCollections", MORE_COLLECTIONS),
        ("buffers", BUFFERS),
        ("foundation", FOUNDATION),
        ("foundationText", FOUNDATION_TEXT),
        ("format", FORMAT),
        ("json", JSON),
        ("foundationData", FOUNDATION_DATA),
        ("dataCollection", DATA_COLLECTION),
        ("dataBuffers", DATA_BUFFERS),
        ("foundationJSON", FOUNDATION_JSON),
        ("dates", DATES),
        ("urls", URLS),
        ("urlsJSON", URLS_JSON),
        ("filesURLs", FILES_URLS),
        ("decimals", DECIMALS),
        ("decimalsJSON", DECIMALS_JSON),
        ("regex", REGEX),
        ("regex_builder", REGEX_BUILDER),
        ("mirror", MIRROR),
        ("keyPaths", KEY_PATHS),
        ("comparators", COMPARATORS),
        ("volatile", VOLATILE),
        ("synchronization", SYNCHRONIZATION),
        ("concurrency", super::concurrency::PRELUDE),
        ("taskLocals", super::concurrency::TASK_LOCALS),
        ("asyncSequences", super::concurrency::PIPES),
        ("lowering", include_str!("../../selfhost/support.swift")),
        ("runtime", include_str!("../../selfhost/support.tir")),
        ("runtimeOne", include_str!("../../selfhost/one.tir")),
        ("runtimeParallel", include_str!("../../selfhost/parallel.tir")),
        crate::testing::PARTS[0],
        crate::testing::PARTS[1],
        crate::testing::PARTS[2],
        crate::testing::PARTS[3],
        ("names", &names.join("\n")),
    ];
    let extras = super::extras::ALL.iter().map(|x| (x.section, x.source));
    sections.into_iter().chain(extras).map(|(name, text)| format!("// === {name} ===\n{}\n", text.trim_end())).collect()
}

/// The library's top-level declarations, whichever modules a program
/// imports: whether each is a function.
pub(super) fn library_names() -> &'static std::collections::HashMap<String, bool> {
    static NAMES: std::sync::OnceLock<std::collections::HashMap<String, bool>> = std::sync::OnceLock::new();
    NAMES.get_or_init(|| {
        let sources = [
            PRELUDE,
            MEMBERS,
            LITERALS,
            FOUNDATION,
            FORMAT,
            JSON,
            FOUNDATION_DATA,
            FOUNDATION_JSON,
            VOLATILE,
            SYNCHRONIZATION,
            super::concurrency::PRELUDE,
        ];
        let mut out = std::collections::HashMap::new();
        for src in sources {
            let tokens = crate::lexer::lex(src).expect("the standard library lexes");
            for item in crate::parser::parse(tokens).expect("the standard library parses").items {
                let name = match &item {
                    // (A program has its own, for its global variables.)
                    Item::Enum(e) if e.name == FILE_GLOBALS => continue,
                    Item::Protocol(p) => &p.name,
                    Item::TypeAlias { name, .. } => name,
                    other => match item_name(other) {
                        Some(n) => n,
                        None => continue,
                    },
                };
                out.insert(name.to_string(), matches!(item, Item::Func(_)));
            }
        }
        for p in super::protocols::BUILTIN_PROTOCOLS.iter().chain(&["Error", "InlineArray"]) {
            out.insert(p.to_string(), false);
        }
        out
    })
}

/// The names the program's items declare.
pub(super) fn own_names(program: &Program) -> std::collections::HashSet<String> {
    declared_names(&program.items)
}

/// Whether the encoding `e` is not `.utf8`.
fn other_encoding(e: &Expr) -> bool {
    !matches!(&e.kind, ExprKind::ImplicitMember(m, _) | ExprKind::Member(_, m, _) if m == "utf8")
}

/// Foundation's `String(contentsOfFile:encoding:)` and
/// `write(toFile:atomically:encoding:)` become calls of the library's
/// functions.
pub(super) fn foundation_call(e: &mut Expr) -> Result<()> {
    let ExprKind::Call { callee, args, target } = &mut e.kind else { return Ok(()) };
    let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
    // `String(data: d, encoding: .utf8)` (sema's
    // `bytes_call` does `String(decoding: d, as: UTF8.self)`).
    if let Callee::Name(n, span) = callee {
        let simple = match (n.as_str(), labels.as_slice()) {
            ("String", [Some("data"), Some("encoding")]) if !other_encoding(&args[1].value) => {
                Some("__tsStringFromData")
            }
            _ => None,
        };
        if let Some(func) = simple {
            let span = *span;
            args.truncate(1);
            args[0].label = None;
            *callee = Callee::Name(func.to_string(), span);
            *target = CallTarget::Unresolved;
            return Ok(());
        }
    }
    // `String(format: f, locale: l, a, b)`: there are only
    // English texts.
    if matches!(callee, Callee::Name(n, _) if n == "String")
        && matches!(labels.as_slice(), [Some("format"), Some("locale"), ..])
    {
        args.remove(1);
        return foundation_call(e);
    }
    // `String(format: f, arguments: all)`
    if let Callee::Name(n, span) = callee
        && n == "String"
        && labels == [Some("format"), Some("arguments")]
    {
        let (span, at) = (*span, args[1].value.span);
        let list = Callee::Name("__tsFormatArgs".into(), at);
        let value = std::mem::replace(&mut args[1].value, Expr::new(ExprKind::Nil, at));
        let args_of = vec![Arg { label: None, value }];
        args[1].value = Expr::new(ExprKind::Call { callee: list, args: args_of, target: CallTarget::Unresolved }, at);
        for a in args.iter_mut() {
            a.label = None;
        }
        *callee = Callee::Name("__tsFormat".into(), span);
        *target = CallTarget::Unresolved;
        return Ok(());
    }
    // `String(format: f, a, b)`: `__tsFormat(f, [__tsFormatArg(a), ...])`.
    if let Callee::Name(n, span) = callee
        && n == "String"
        && labels.first() == Some(&Some("format"))
        && labels[1..].iter().all(Option::is_none)
    {
        let span = *span;
        let mut all = std::mem::take(args);
        let rest: Vec<Expr> = all
            .drain(1..)
            .map(|a| {
                let s = a.value.span;
                Expr::new(
                    ExprKind::Call {
                        callee: Callee::Name("__tsFormatArg".into(), s),
                        args: vec![Arg { label: None, value: a.value }],
                        target: CallTarget::Unresolved,
                    },
                    s,
                )
            })
            .collect();
        all[0].label = None;
        all.push(Arg { label: None, value: Expr::new(ExprKind::ArrayLit(rest), span) });
        *args = all;
        *callee = Callee::Name("__tsFormat".into(), span);
        *target = CallTarget::Unresolved;
        return Ok(());
    }
    let (func, span, recv) = match callee {
        Callee::Name(n, span) if n == "String" && labels == [Some("contentsOfFile"), Some("encoding")] => {
            ("__tsContentsOfFile", *span, None)
        }
        Callee::Name(n, span) if n == "String" && labels == [Some("contentsOf"), Some("encoding")] => {
            ("__tsContentsOfURL", *span, None)
        }
        Callee::Method(recv, n, span)
            if n == "write"
                && matches!(labels.as_slice(), [Some("toFile" | "to"), Some("atomically"), Some("encoding")]) =>
        {
            let r = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, *span));
            (if labels[0] == Some("to") { "__tsWriteStringTo" } else { "__tsWriteString" }, *span, Some(r))
        }
        Callee::Method(recv, n, span) if n == "data" && labels == [Some("using")] => {
            let r = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, *span));
            ("__tsDataOfString", *span, Some(r))
        }
        _ => return Ok(()),
    };
    let encoding = args.pop().unwrap();
    // Any but UTF-8 is for the functions of `encodings.swift`.
    let other = other_encoding(&encoding.value);
    if let (ExprKind::ImplicitMember(m, _), true) = (&encoding.value.kind, other)
        && !super::extras::ENCODING_NAMES.contains(&m.as_str())
    {
        return Err(Diagnostic::error(encoding.value.span, format!("the encoding '.{m}' is not supported")));
    }
    if recv.is_some() {
        // `atomically:` changes nothing here.
        args.pop();
    }
    let mut new_args: Vec<Arg> = recv.into_iter().map(|r| Arg { label: None, value: r }).collect();
    for mut a in args.drain(..) {
        a.label = None;
        new_args.push(a);
    }
    *args = new_args;
    let mut func = func.to_string();
    if other {
        func = if func == "__tsDataOfString" { "__String_data".into() } else { func + "In" };
        let label = (func == "__String_data").then(|| "using".to_string());
        args.push(Arg { label, value: encoding.value });
    }
    *callee = Callee::Name(func, span);
    *target = CallTarget::Unresolved;
    Ok(())
}
