// Looking for one collection in another, for the programs that do.

// Where `part` is in `all`, without overlaps.
func __tsPlaces<T: Equatable>(_ all: [T], _ part: [T], _ most: Int = Int.max) -> [Range<Int>] {
    var out: [Range<Int>] = []
    let n = part.count
    var i = 0
    while out.count < most && i + n <= all.count {
        var k = 0
        while k < n && all[i + k] == part[k] {
            k += 1
        }
        if k == n {
            out.append(i..<i + n)
            // (Nothing is everywhere.)
            i += max(n, 1)
        } else {
            i += 1
        }
    }
    return out
}

func __tsReplacing<T: Equatable>(_ all: [T], _ other: [T], _ made: [T], _ most: Int) -> [T] {
    var out: [T] = []
    var at = 0
    for r in __tsPlaces(all, other, most) {
        out += all[at..<r.lowerBound]
        out += made
        at = r.upperBound
    }
    out += all[at...]
    return out
}

func __tsStarts<T: Equatable>(_ all: [T], _ part: [T]) -> Bool {
    all.count >= part.count && (0..<part.count).allSatisfy { all[$0] == part[$0] }
}

// (In the library, arrays have no methods of extensions.)
extension Array where Element: Equatable {
    func ranges<C: Collection>(of other: C) -> [Range<Int>] where C.Element == Element {
        __tsPlaces(self, Array(other))
    }
    func firstRange<C: Collection>(of other: C) -> Range<Int>? where C.Element == Element {
        __tsPlaces(self, Array(other), 1).first
    }
    func contains<C: Collection>(_ other: C) -> Bool where C.Element == Element {
        !__tsPlaces(self, Array(other), 1).isEmpty
    }
    func trimmingPrefix<S: Sequence>(_ prefix: S) -> ArraySlice<Element> where S.Element == Element {
        let p = Array(prefix)
        return __tsStarts(self, p) ? self[p.count...] : self[0...]
    }
    mutating func trimPrefix<S: Sequence>(_ prefix: S) where S.Element == Element {
        let p = Array(prefix)
        if __tsStarts(self, p) {
            self = Array(self[p.count...])
        }
    }
    func split<C: Collection>(
        separator: C, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [ArraySlice<Element>] where C.Element == Element {
        var out: [ArraySlice<Element>] = []
        var at = 0
        for r in __tsPlaces(self, Array(separator)) {
            if out.count == maxSplits {
                break
            }
            if r.lowerBound > at || !omittingEmptySubsequences {
                out.append(self[at..<r.lowerBound])
            }
            at = r.upperBound
        }
        if at < count || !omittingEmptySubsequences {
            out.append(self[at...])
        }
        return out
    }
    func replacing<C: Collection, R: Collection>(
        _ other: C, with new: R, maxReplacements: Int = Int.max
    ) -> [Element] where C.Element == Element, R.Element == Element {
        __tsReplacing(self, Array(other), Array(new), maxReplacements)
    }
    mutating func replace<C: Collection, R: Collection>(
        _ other: C, with new: R, maxReplacements: Int = Int.max
    ) where C.Element == Element, R.Element == Element {
        self = __tsReplacing(self, Array(other), Array(new), maxReplacements)
    }
}

extension Array {
    func trimmingPrefix(while predicate: (Element) throws -> Bool) rethrows -> ArraySlice<Element> {
        try drop(while: predicate)
    }
}

extension Substring {
    // Where `part` is, whole characters only.
    func __places(_ part: String, _ most: Int = Int.max) -> [Range<String.Index>] {
        var starts = Array(indices)
        starts.append(endIndex)
        return __tsPlaces(Array(self), Array(part), most).map { starts[$0.lowerBound]..<starts[$0.upperBound] }
    }
    func ranges(of other: String) -> [Range<String.Index>] { __places(other) }
    func firstRange(of other: String) -> Range<String.Index>? { __places(other, 1).first }
    func trimmingPrefix(_ prefix: String) -> Substring { hasPrefix(prefix) ? dropFirst(prefix.count) : self }
    func trimmingPrefix(while predicate: (Character) throws -> Bool) rethrows -> Substring {
        try drop(while: predicate)
    }
    func split(
        separator: String, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        var out: [Substring] = []
        var at = startIndex
        for r in __places(separator) {
            if out.count == maxSplits {
                break
            }
            if r.lowerBound > at || !omittingEmptySubsequences {
                out.append(self[at..<r.lowerBound])
            }
            at = r.upperBound
        }
        if at < endIndex || !omittingEmptySubsequences {
            out.append(self[at..<endIndex])
        }
        return out
    }
    func __replacing(_ other: String, _ new: String, _ most: Int) -> String {
        var out = ""
        var at = startIndex
        for r in __places(other, most) {
            out += String(self[at..<r.lowerBound])
            out += new
            at = r.upperBound
        }
        out += String(self[at..<endIndex])
        return out
    }
    func replacing(_ other: String, with new: String, maxReplacements: Int = Int.max) -> Substring {
        Substring(__replacing(other, new, maxReplacements))
    }
}

extension String {
    func ranges(of other: String) -> [Range<String.Index>] { Substring(self).__places(other) }
    func firstRange(of other: String) -> Range<String.Index>? { Substring(self).__places(other, 1).first }
    func trimmingPrefix(_ prefix: String) -> Substring { Substring(self).trimmingPrefix(prefix) }
    func trimmingPrefix(while predicate: (Character) throws -> Bool) rethrows -> Substring {
        try drop(while: predicate)
    }
    mutating func trimPrefix(_ prefix: String) { self = String(trimmingPrefix(prefix)) }
    mutating func trimPrefix(while predicate: (Character) throws -> Bool) rethrows {
        self = String(try trimmingPrefix(while: predicate))
    }
    func split(
        separator: String, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        Substring(self).split(
            separator: separator, maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences)
    }
    func replacing(_ other: String, with new: String, maxReplacements: Int = Int.max) -> String {
        Substring(self).__replacing(other, new, maxReplacements)
    }
    mutating func replace(_ other: String, with new: String, maxReplacements: Int = Int.max) {
        self = Substring(self).__replacing(other, new, maxReplacements)
    }
}
