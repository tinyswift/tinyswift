// The views of strings, for programs that use their indices. (Where it makes
// no difference `s.utf8` is an array.) One that goes from the start to the end
// of its string, or is a part of it.
struct __UTF8View: BidirectionalCollection, CustomStringConvertible, CustomDebugStringConvertible {
    typealias Index = __StringIndex
    typealias SubSequence = __UTF8Part
    let __base: String
    init(_ s: String) { __base = s }
    init(_ v: __UTF8View) { __base = v.__base }
    var startIndex: __StringIndex { return __StringIndex(_offset: 0) }
    var endIndex: __StringIndex { return __StringIndex(_offset: _tsStrCount(__base)) }
    var count: Int { return _tsStrCount(__base) }
    var isEmpty: Bool { return _tsStrCount(__base) == 0 }
    var description: String { return __base }
    var debugDescription: String { return "UTF8View(" + __base.debugDescription + ")" }
    func index(after i: __StringIndex) -> __StringIndex { return __StringIndex(_offset: i._offset + 1) }
    func index(before i: __StringIndex) -> __StringIndex {
        precondition(i._offset > 0, "String index is out of bounds")
        return __StringIndex(_offset: i._offset - 1)
    }
    func index(_ i: __StringIndex, offsetBy n: Int) -> __StringIndex {
        let at = i._offset + n
        precondition(at >= 0 && at <= _tsStrCount(__base), "String index is out of bounds")
        return __StringIndex(_offset: at)
    }
    func index(_ i: __StringIndex, offsetBy n: Int, limitedBy limit: __StringIndex) -> __StringIndex? {
        let at = i._offset + n
        if n >= 0 ? i <= limit && at > limit._offset : i >= limit && at < limit._offset {
            return nil
        }
        return index(i, offsetBy: n)
    }
    func distance(from a: __StringIndex, to b: __StringIndex) -> Int { return b._offset - a._offset }
    subscript(i: __StringIndex) -> UInt8 {
        precondition(i._offset >= 0 && i._offset < _tsStrCount(__base), "String index is out of bounds")
        return _tsStrByteAt(__base, i._offset)
    }
    subscript(bounds: Range<__StringIndex>) -> __UTF8Part {
        precondition(
            bounds.lowerBound._offset >= 0 && bounds.upperBound._offset <= _tsStrCount(__base),
            "String index range is out of bounds")
        return __UTF8Part(__base: __base, __lo: bounds.lowerBound._offset, __hi: bounds.upperBound._offset)
    }
}
struct __UTF8Part: BidirectionalCollection, CustomStringConvertible, CustomDebugStringConvertible {
    typealias Index = __StringIndex
    typealias SubSequence = __UTF8Part
    let __base: String
    var __lo: Int
    var __hi: Int
    init(__base: String, __lo: Int, __hi: Int) {
        self.__base = __base
        self.__lo = __lo
        self.__hi = __hi
    }
    init(_ s: Substring) { self.init(__base: s.__base, __lo: s.__lo, __hi: s.__hi) }
    init(_ v: __UTF8View) { self.init(__base: v.__base, __lo: 0, __hi: _tsStrCount(v.__base)) }
    var base: __UTF8View { return __UTF8View(__base) }
    var startIndex: __StringIndex { return __StringIndex(_offset: __lo) }
    var endIndex: __StringIndex { return __StringIndex(_offset: __hi) }
    var count: Int { return __hi - __lo }
    var isEmpty: Bool { return __hi == __lo }
    var description: String { return _tsSubstring(__base, __lo, __hi) }
    var debugDescription: String { return description.debugDescription }
    func index(after i: __StringIndex) -> __StringIndex { return __StringIndex(_offset: i._offset + 1) }
    func index(before i: __StringIndex) -> __StringIndex { return __StringIndex(_offset: i._offset - 1) }
    func index(_ i: __StringIndex, offsetBy n: Int) -> __StringIndex { return __StringIndex(_offset: i._offset + n) }
    func index(_ i: __StringIndex, offsetBy n: Int, limitedBy limit: __StringIndex) -> __StringIndex? {
        return base.index(i, offsetBy: n, limitedBy: limit)
    }
    func distance(from a: __StringIndex, to b: __StringIndex) -> Int { return b._offset - a._offset }
    subscript(i: __StringIndex) -> UInt8 {
        precondition(i._offset >= __lo && i._offset < __hi, "Substring index is out of bounds")
        return _tsStrByteAt(__base, i._offset)
    }
    subscript(bounds: Range<__StringIndex>) -> __UTF8Part {
        precondition(
            bounds.lowerBound._offset >= __lo && bounds.upperBound._offset <= __hi,
            "Substring index range is out of bounds")
        return __UTF8Part(__base: __base, __lo: bounds.lowerBound._offset, __hi: bounds.upperBound._offset)
    }
    // Whether it starts and ends where characters' scalars do.
    var __isText: Bool {
        return _tsScalarStart(__base, __lo) == __lo && _tsScalarStart(__base, __hi) == __hi
    }
}
// How many bytes the scalar with this first byte has.
func __tsScalarLength(_ b: UInt8) -> Int {
    return b < 0x80 ? 1 : b < 0xE0 ? 2 : b < 0xF0 ? 3 : 4
}
func __tsScalarOf(_ s: String, _ i: Int) -> UInt32 {
    let b = _tsStrByteAt(s, i)
    let n = __tsScalarLength(b)
    if n == 1 {
        return UInt32(b)
    }
    var v = UInt32(b) & (n == 2 ? 0x1F : n == 3 ? 0x0F : 0x07)
    for k in 1..<n {
        v = v << 6 | UInt32(_tsStrByteAt(s, i + k) & 0x3F)
    }
    return v
}
struct __ScalarView: BidirectionalCollection, RangeReplaceableCollection, CustomStringConvertible,
    CustomDebugStringConvertible
{
    typealias Index = __StringIndex
    typealias SubSequence = __ScalarPart
    var __base: String
    init() { __base = "" }
    init(_ s: String) { __base = s }
    init<S: Sequence>(_ scalars: S) where S.Element == Unicode.Scalar {
        __base = ""
        append(contentsOf: scalars)
    }
    var startIndex: __StringIndex { return __StringIndex(_offset: 0) }
    var endIndex: __StringIndex { return __StringIndex(_offset: _tsStrCount(__base)) }
    var isEmpty: Bool { return _tsStrCount(__base) == 0 }
    var description: String { return __base }
    var debugDescription: String { return "StringUnicodeScalarView(" + __base.debugDescription + ")" }
    func index(after i: __StringIndex) -> __StringIndex {
        let at = __tsStrOffset(__base, i)
        precondition(at < _tsStrCount(__base), "String index is out of bounds")
        return __StringIndex(_offset: at + __tsScalarLength(_tsStrByteAt(__base, at)))
    }
    func index(before i: __StringIndex) -> __StringIndex {
        let at = __tsStrOffset(__base, i)
        precondition(at > 0, "String index is out of bounds")
        return __StringIndex(_offset: _tsScalarStart(__base, at - 1))
    }
    subscript(i: __StringIndex) -> Unicode.Scalar {
        let at = __tsStrOffset(__base, i)
        precondition(at < _tsStrCount(__base), "String index is out of bounds")
        return Unicode.Scalar(_value: __tsScalarOf(__base, at))
    }
    subscript(bounds: Range<__StringIndex>) -> __ScalarPart {
        return __ScalarPart(
            __base: __base, __lo: __tsStrOffset(__base, bounds.lowerBound),
            __hi: __tsStrOffset(__base, bounds.upperBound))
    }
    mutating func append(_ u: Unicode.Scalar) {
        __base += String(Character(u))
    }
    mutating func append<S: Sequence>(contentsOf scalars: S) where S.Element == Unicode.Scalar {
        for u in scalars {
            __base += String(Character(u))
        }
    }
    mutating func replaceSubrange<C: Collection>(_ range: Range<__StringIndex>, with new: C)
    where C.Element == Unicode.Scalar {
        let end = _tsSubstring(__base, __tsStrOffset(__base, range.upperBound), _tsStrCount(__base))
        __base = _tsSubstring(__base, 0, __tsStrOffset(__base, range.lowerBound))
        append(contentsOf: new)
        __base += end
    }
    func filter(_ test: (Unicode.Scalar) throws -> Bool) rethrows -> __ScalarView {
        var out = __ScalarView()
        for u in self where try test(u) {
            out.append(u)
        }
        return out
    }
}
struct __ScalarPart: BidirectionalCollection, CustomStringConvertible, CustomDebugStringConvertible {
    typealias Index = __StringIndex
    typealias SubSequence = __ScalarPart
    let __base: String
    var __lo: Int
    var __hi: Int
    init(__base: String, __lo: Int, __hi: Int) {
        self.__base = __base
        self.__lo = __lo
        self.__hi = __hi
    }
    init(_ s: Substring) { self.init(__base: s.__base, __lo: s.__lo, __hi: s.__hi) }
    init(_ v: __ScalarView) { self.init(__base: v.__base, __lo: 0, __hi: _tsStrCount(v.__base)) }
    var base: __ScalarView { return __ScalarView(__base) }
    var startIndex: __StringIndex { return __StringIndex(_offset: __lo) }
    var endIndex: __StringIndex { return __StringIndex(_offset: __hi) }
    var isEmpty: Bool { return __hi == __lo }
    var description: String { return _tsSubstring(__base, __lo, __hi) }
    var debugDescription: String { return description.debugDescription }
    func index(after i: __StringIndex) -> __StringIndex { return base.index(after: i) }
    func index(before i: __StringIndex) -> __StringIndex { return base.index(before: i) }
    subscript(i: __StringIndex) -> Unicode.Scalar {
        precondition(i._offset >= __lo && i._offset < __hi, "Substring index is out of bounds")
        return base[i]
    }
    subscript(bounds: Range<__StringIndex>) -> __ScalarPart {
        precondition(
            bounds.lowerBound._offset >= __lo && bounds.upperBound._offset <= __hi,
            "Substring index range is out of bounds")
        return base[bounds]
    }
    func filter(_ test: (Unicode.Scalar) throws -> Bool) rethrows -> __ScalarView {
        var out = __ScalarView()
        for u in self where try test(u) {
            out.append(u)
        }
        return out
    }
}
// The second half of a pair of units is at the third byte of its scalar.
struct __UTF16View: BidirectionalCollection, CustomStringConvertible, CustomDebugStringConvertible {
    typealias Index = __StringIndex
    typealias SubSequence = __UTF16View
    let __base: String
    var __lo: Int
    var __hi: Int
    init(__base: String, __lo: Int, __hi: Int) {
        self.__base = __base
        self.__lo = __lo
        self.__hi = __hi
    }
    init(_ s: String) { self.init(__base: s, __lo: 0, __hi: _tsStrCount(s)) }
    init(_ s: Substring) { self.init(__base: s.__base, __lo: s.__lo, __hi: s.__hi) }
    init(_ v: __UTF16View) { self = v }
    var startIndex: __StringIndex { return __StringIndex(_offset: __lo) }
    var endIndex: __StringIndex { return __StringIndex(_offset: __hi) }
    var isEmpty: Bool { return __hi == __lo }
    var count: Int {
        var n = 0
        var i = __lo
        while i < __hi {
            i = __after(i)
            n += 1
        }
        return n
    }
    var description: String { return _tsSubstring(__base, __lo, __hi) }
    var debugDescription: String { return "StringUTF16(" + description.debugDescription + ")" }
    func __after(_ i: Int) -> Int {
        let b = _tsStrByteAt(__base, i)
        if b & 0xC0 == 0x80 {
            return Swift.min(i + 2, _tsStrCount(__base))
        }
        return b >= 0xF0 ? i + 2 : i + __tsScalarLength(b)
    }
    func index(after i: __StringIndex) -> __StringIndex {
        precondition(i._offset >= 0 && i._offset < _tsStrCount(__base), "String index is out of bounds")
        return __StringIndex(_offset: __after(i._offset))
    }
    func index(before i: __StringIndex) -> __StringIndex {
        precondition(i._offset > 0, "String index is out of bounds")
        let at = _tsScalarStart(__base, i._offset - 1)
        return __StringIndex(_offset: i._offset - at == 4 ? at + 2 : at)
    }
    subscript(i: __StringIndex) -> UInt16 {
        precondition(i._offset >= __lo && i._offset < __hi, "String index is out of bounds")
        let at = _tsScalarStart(__base, i._offset)
        let v = __tsScalarOf(__base, at)
        if v < 0x10000 {
            return UInt16(v)
        }
        return i._offset == at ? UInt16(0xD800 + ((v - 0x10000) >> 10)) : UInt16(0xDC00 + ((v - 0x10000) & 0x3FF))
    }
    subscript(bounds: Range<__StringIndex>) -> __UTF16View {
        precondition(
            bounds.lowerBound._offset >= __lo && bounds.upperBound._offset <= __hi,
            "String index range is out of bounds")
        return __UTF16View(__base: __base, __lo: bounds.lowerBound._offset, __hi: bounds.upperBound._offset)
    }
}
extension String {
    var __utf8View: __UTF8View { return __UTF8View(self) }
    var __utf16View: __UTF16View { return __UTF16View(self) }
    var __scalarView: __ScalarView {
        get { return __ScalarView(self) }
        set { self = newValue.__base }
    }
}
extension Character {
    var __utf8View: __UTF8View { return __UTF8View(String(self)) }
    var __utf16View: __UTF16View { return __UTF16View(String(self)) }
    var __scalarView: __ScalarView { return __ScalarView(String(self)) }
}
extension Substring {
    var __utf8View: __UTF8Part { return __UTF8Part(self) }
    var __scalarView: __ScalarPart { return __ScalarPart(self) }
    var __utf16View: __UTF16View { return __UTF16View(self) }
    init(_ v: __UTF8Part) {
        self.init(__base: v.__base, __lo: _tsScalarStart(v.__base, v.__lo), __hi: _tsScalarStart(v.__base, v.__hi))
    }
    init(_ v: __ScalarPart) { self.init(__base: v.__base, __lo: v.__lo, __hi: v.__hi) }
}
// (`String(v)` of the others takes their description.)
func __String_init(_ v: __UTF8Part) -> String? { return v.__isText ? v.description : nil }
func __String_init(_ v: __UTF16View) -> String? {
    return _tsScalarStart(v.__base, v.__lo) == v.__lo && _tsScalarStart(v.__base, v.__hi) == v.__hi
        ? v.description : nil
}
extension __StringIndex {
    init?(_ i: __StringIndex, within s: String) {
        guard i._offset <= _tsStrCount(s), _tsScalarStart(s, i._offset) == i._offset,
            i._offset == 0 || i._offset == _tsStrCount(s)
            || _tsGraphemeEnd(s, _tsGraphemeStart(s, i._offset)) == i._offset
        else {
            return nil
        }
        self = i
    }
    func samePosition(in s: String) -> __StringIndex? { return __StringIndex(self, within: s) }
    func samePosition(in v: __UTF8View) -> __StringIndex? { return self }
    func samePosition(in v: __UTF16View) -> __StringIndex? {
        return _tsScalarStart(v.__base, _offset) == _offset ? self : nil
    }
    func samePosition(in v: __ScalarView) -> __StringIndex? {
        return _tsScalarStart(v.__base, _offset) == _offset ? self : nil
    }
}
