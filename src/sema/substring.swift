// `Substring`: part of a string, sharing it and its indices. The bounds are
// byte offsets of the string. A member that is not here is the string's, of
// a copy (see `substring.rs`).
struct Substring: Sequence, Hashable, Comparable, CustomStringConvertible, CustomDebugStringConvertible,
    ExpressibleByStringInterpolation
{
    var __base: String
    var __lo: Int
    var __hi: Int
    init(__base: String, __lo: Int, __hi: Int) {
        self.__base = __base
        self.__lo = __lo
        self.__hi = __hi
    }
    init() {
        self.init(__base: "", __lo: 0, __hi: 0)
    }
    init(_ text: String) {
        self.init(__base: text, __lo: 0, __hi: _tsStrCount(text))
    }
    init(_ text: Substring) {
        self = text
    }
    init(_ c: Character) {
        self.init(String(c))
    }
    init(stringLiteral value: String) {
        self.init(value)
    }
    var base: String {
        return __base
    }
    var startIndex: __StringIndex {
        return __StringIndex(_offset: __lo)
    }
    var endIndex: __StringIndex {
        return __StringIndex(_offset: __hi)
    }
    var isEmpty: Bool {
        return __lo == __hi
    }
    var first: Character? {
        return isEmpty ? nil : __character(__lo)
    }
    var last: Character? {
        return isEmpty ? nil : __character(__before(__hi))
    }
    var count: Int {
        var n = 0
        var i = __lo
        while i < __hi {
            i = __after(i)
            n += 1
        }
        return n
    }
    // The offsets of the characters after and before the one at `i`. The
    // substring may end inside a character of the string.
    func __after(_ i: Int) -> Int {
        return Swift.min(_tsGraphemeEnd(__base, i), __hi)
    }
    func __before(_ i: Int) -> Int {
        return Swift.max(_tsGraphemeStart(__base, i), __lo)
    }
    func __character(_ i: Int) -> Character {
        if _tsGraphemeEnd(__base, i) <= __hi {
            return _tsCharacterAt(__base, i)
        }
        return _tsCharacterAt(_tsSubstring(__base, i, __hi), 0)
    }
    func __offset(_ i: __StringIndex) -> Int {
        precondition(i._offset >= __lo && i._offset <= __hi, "Substring index is out of bounds")
        return _tsScalarStart(__base, i._offset)
    }
    func __part(_ lo: Int, _ hi: Int) -> Substring {
        return Substring(__base: __base, __lo: lo, __hi: hi)
    }
    func __advanced(_ k: Int) -> Int {
        var at = __lo
        var left = k
        while left > 0 && at < __hi {
            at = __after(at)
            left -= 1
        }
        return at
    }
    func __retreated(_ k: Int) -> Int {
        var at = __hi
        var left = k
        while left > 0 && at > __lo {
            at = __before(at)
            left -= 1
        }
        return at
    }
    func index(after i: __StringIndex) -> __StringIndex {
        precondition(i._offset < __hi, "Substring index is out of bounds")
        return __StringIndex(_offset: __after(__offset(i)))
    }
    func index(before i: __StringIndex) -> __StringIndex {
        precondition(i._offset > __lo, "Substring index is out of bounds")
        return __StringIndex(_offset: __before(__offset(i)))
    }
    func index(_ i: __StringIndex, offsetBy n: Int) -> __StringIndex {
        var at = i
        for _ in 0..<Swift.max(n, -n) {
            at = n > 0 ? index(after: at) : index(before: at)
        }
        return at
    }
    func index(_ i: __StringIndex, offsetBy n: Int, limitedBy limit: __StringIndex) -> __StringIndex? {
        var at = i
        for _ in 0..<Swift.max(n, -n) {
            if at == limit {
                return nil
            }
            at = n > 0 ? index(after: at) : index(before: at)
        }
        return at
    }
    func distance(from a: __StringIndex, to b: __StringIndex) -> Int {
        if b < a {
            return -distance(from: b, to: a)
        }
        return __part(__offset(a), __offset(b)).count
    }
    var indices: [__StringIndex] {
        var out: [__StringIndex] = []
        var i = __lo
        while i < __hi {
            out.append(__StringIndex(_offset: i))
            i = __after(i)
        }
        return out
    }
    func firstIndex(where test: (Character) throws -> Bool) rethrows -> __StringIndex? {
        var i = __lo
        while i < __hi {
            if try test(__character(i)) {
                return __StringIndex(_offset: i)
            }
            i = __after(i)
        }
        return nil
    }
    func firstIndex(of x: Character) -> __StringIndex? {
        return firstIndex(where: { (c: Character) -> Bool in c == x })
    }
    func lastIndex(where test: (Character) throws -> Bool) rethrows -> __StringIndex? {
        var i = __hi
        while i > __lo {
            i = __before(i)
            if try test(__character(i)) {
                return __StringIndex(_offset: i)
            }
        }
        return nil
    }
    func lastIndex(of x: Character) -> __StringIndex? {
        return lastIndex(where: { (c: Character) -> Bool in c == x })
    }
    subscript(i: __StringIndex) -> Character {
        precondition(i._offset < __hi, "Substring index is out of bounds")
        return __character(__offset(i))
    }
    subscript(bounds: Range<__StringIndex>) -> Substring {
        return __part(__offset(bounds.lowerBound), __offset(bounds.upperBound))
    }
    subscript(bounds: ClosedRange<__StringIndex>) -> Substring {
        return __part(__offset(bounds.lowerBound), __offset(index(after: bounds.upperBound)))
    }
    subscript(bounds: PartialRangeFrom<__StringIndex>) -> Substring {
        return suffix(from: bounds.lowerBound)
    }
    subscript(bounds: PartialRangeUpTo<__StringIndex>) -> Substring {
        return prefix(upTo: bounds.upperBound)
    }
    subscript(bounds: PartialRangeThrough<__StringIndex>) -> Substring {
        return prefix(through: bounds.upperBound)
    }
    func prefix(upTo end: __StringIndex) -> Substring {
        return __part(__lo, __offset(end))
    }
    func prefix(through end: __StringIndex) -> Substring {
        return prefix(upTo: index(after: end))
    }
    func suffix(from start: __StringIndex) -> Substring {
        return __part(__offset(start), __hi)
    }
    func prefix(_ n: Int) -> Substring {
        precondition(n >= 0, "Can't take a prefix of negative length from a collection")
        return __part(__lo, __advanced(n))
    }
    func suffix(_ n: Int) -> Substring {
        precondition(n >= 0, "Can't take a suffix of negative length from a collection")
        return __part(__retreated(n), __hi)
    }
    func dropFirst(_ n: Int = 1) -> Substring {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __part(__advanced(n), __hi)
    }
    func dropLast(_ n: Int = 1) -> Substring {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __part(__lo, __retreated(n))
    }
    func __end(_ test: (Character) throws -> Bool) rethrows -> Int {
        var i = __lo
        while i < __hi, try test(__character(i)) {
            i = __after(i)
        }
        return i
    }
    func prefix(while test: (Character) throws -> Bool) rethrows -> Substring {
        return __part(__lo, try __end(test))
    }
    func drop(while test: (Character) throws -> Bool) rethrows -> Substring {
        return __part(try __end(test), __hi)
    }
    func filter(_ test: (Character) throws -> Bool) rethrows -> Substring {
        var out = ""
        var i = __lo
        while i < __hi {
            let c = __character(i)
            if try test(c) {
                out.append(c)
            }
            i = __after(i)
        }
        return Substring(out)
    }
    func split(
        maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true,
        whereSeparator isSeparator: (Character) throws -> Bool
    ) rethrows -> [Substring] {
        precondition(maxSplits >= 0, "Must take zero or more splits")
        var out: [Substring] = []
        var start = __lo
        var i = __lo
        while i < __hi && out.count < maxSplits {
            let after = __after(i)
            if try isSeparator(__character(i)) {
                if i > start || !omittingEmptySubsequences {
                    out.append(__part(start, i))
                }
                start = after
            }
            i = after
        }
        if start < __hi || !omittingEmptySubsequences {
            out.append(__part(start, __hi))
        }
        return out
    }
    func split(
        separator: Character, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        if isEmpty || _tsGraphemeEnd(__base, __before(__hi)) > __hi {
            // (It ends inside a character of the string.)
            return split(
                maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences,
                whereSeparator: { (c: Character) -> Bool in c == separator })
        }
        precondition(maxSplits >= 0, "Must take zero or more splits")
        var out: [Substring] = []
        var start = __lo
        var i = __lo
        while out.count < maxSplits {
            i = _tsFindCharacter(__base, i, separator)
            if i >= __hi {
                break
            }
            if i > start || !omittingEmptySubsequences {
                out.append(__part(start, i))
            }
            i = _tsGraphemeEnd(__base, i)
            start = i
        }
        if start < __hi || !omittingEmptySubsequences {
            out.append(__part(start, __hi))
        }
        return out
    }
    mutating func append(_ c: Character) {
        append(contentsOf: String(c))
    }
    mutating func append(contentsOf text: String) {
        __own()
        __base += text
        __hi = _tsStrCount(__base)
    }
    // The same characters at the same indices, with nothing after them.
    mutating func __own() {
        if __hi != _tsStrCount(__base) {
            __base = _tsSubstring(__base, 0, __hi)
        }
    }
    mutating func insert(_ c: Character, at i: __StringIndex) {
        insert(contentsOf: String(c), at: i)
    }
    mutating func insert(contentsOf text: String, at i: __StringIndex) {
        let at = __offset(i)
        __base = _tsSubstring(__base, 0, at) + text + _tsSubstring(__base, at, __hi)
        __hi = _tsStrCount(__base)
    }
    mutating func remove(at i: __StringIndex) -> Character {
        let c = self[i]
        let at = __offset(i)
        __base = _tsSubstring(__base, 0, at) + _tsSubstring(__base, __after(at), __hi)
        __hi = _tsStrCount(__base)
        return c
    }
    mutating func removeSubrange(_ bounds: Range<__StringIndex>) {
        replaceSubrange(bounds, with: "")
    }
    mutating func replaceSubrange(_ bounds: ClosedRange<__StringIndex>, with text: String) {
        replaceSubrange(bounds.lowerBound..<index(after: bounds.upperBound), with: text)
    }
    mutating func replaceSubrange(_ bounds: Range<__StringIndex>, with text: String) {
        let (lo, hi) = (__offset(bounds.lowerBound), __offset(bounds.upperBound))
        __base = _tsSubstring(__base, 0, lo) + text + _tsSubstring(__base, hi, __hi)
        __hi = _tsStrCount(__base)
    }
    mutating func popFirst() -> Character? {
        return isEmpty ? nil : removeFirst()
    }
    mutating func popLast() -> Character? {
        return isEmpty ? nil : removeLast()
    }
    @discardableResult
    mutating func removeFirst() -> Character {
        guard let c = first else {
            fatalError("Can't remove items from an empty collection")
        }
        __lo = __after(__lo)
        return c
    }
    @discardableResult
    mutating func removeLast() -> Character {
        guard let c = last else {
            fatalError("Can't remove last element from an empty collection")
        }
        __hi = __before(__hi)
        return c
    }
    mutating func removeFirst(_ k: Int) {
        precondition(k >= 0 && k <= count, "Can't remove more items from a collection than it contains")
        __lo = __advanced(k)
    }
    mutating func removeLast(_ k: Int) {
        precondition(k >= 0 && k <= count, "Can't remove more items from a collection than it contains")
        __hi = __retreated(k)
    }
    mutating func removeAll(keepingCapacity: Bool = false) {
        self = Substring()
    }
    mutating func removeAll(where test: (Character) throws -> Bool) rethrows {
        self = try filter({ (c: Character) throws -> Bool in !(try test(c)) })
    }
    mutating func reserveCapacity(_ n: Int) {
    }
    func makeIterator() -> __SubstringIterator {
        return __SubstringIterator(__text: self)
    }
    var description: String {
        return _tsSubstring(__base, __lo, __hi)
    }
    var debugDescription: String {
        return description.debugDescription
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(description)
    }
    static func == (a: Substring, b: Substring) -> Bool {
        let n = a.__hi - a.__lo
        let m = b.__hi - b.__lo
        var i = 0
        while i < n && i < m && _tsStrByteAt(a.__base, a.__lo + i) == _tsStrByteAt(b.__base, b.__lo + i) {
            i += 1
        }
        if i == n && i == m {
            return true
        }
        // The first difference decides, unless it is in text that can be written in several ways.
        if (i < n && _tsStrByteAt(a.__base, a.__lo + i) >= 128)
            || (i < m && _tsStrByteAt(b.__base, b.__lo + i) >= 128)
        {
            return a.description == b.description
        }
        return false
    }
    static func < (a: Substring, b: Substring) -> Bool {
        return a.description < b.description
    }
    static func + (a: Substring, b: Substring) -> Substring {
        var out = a
        out.append(contentsOf: b.description)
        return out
    }
    static func += (a: inout Substring, b: Substring) {
        a.append(contentsOf: b.description)
    }
}
struct __SubstringIterator: IteratorProtocol {
    var __text: Substring
    mutating func next() -> Character? {
        if __text.__lo == __text.__hi {
            return nil
        }
        let i = __text.__lo
        __text.__lo = __text.__after(i)
        return __text.__character(i)
    }
}
func __tsJoinedText(_ parts: [Substring], separator: String = "") -> String {
    var out = ""
    for (i, p) in parts.enumerated() {
        if i > 0 {
            out += separator
        }
        out += p.description
    }
    return out
}
