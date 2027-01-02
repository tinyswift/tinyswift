// `RangeSet` and the parts of a collection at one.

struct RangeSet<Bound: Comparable>: Equatable, CustomStringConvertible {
    struct Ranges: RandomAccessCollection, Equatable, CustomStringConvertible {
        var __all: [Range<Bound>]
        init(__all: [Range<Bound>]) { self.__all = __all }
        var startIndex: Int { return 0 }
        var endIndex: Int { return __all.count }
        var count: Int { return __all.count }
        subscript(i: Int) -> Range<Bound> { return __all[i] }
        static func == (a: Ranges, b: Ranges) -> Bool { return a.__all == b.__all }
        var description: String { return "\(__all)" }
    }
    // In order, none empty, with gaps between them.
    var __all: [Range<Bound>]

    init() { __all = [] }
    init(_ range: Range<Bound>) { __all = range.isEmpty ? [] : [range] }
    init<S: Sequence>(_ ranges: S) where S.Element == Range<Bound> {
        __all = []
        for r in ranges { insert(contentsOf: r) }
    }
    init<S: Sequence, C: Collection>(_ indices: S, within collection: C) where S.Element == C.Index, C.Index == Bound {
        __all = []
        for i in indices { insert(i, within: collection) }
    }
    var ranges: Ranges { return Ranges(__all: __all) }
    var isEmpty: Bool { return __all.isEmpty }
    var description: String { return "\(__all)" }

    // The first range that ends at or after `value` (or after it).
    func __first(_ value: Bound, after: Bool) -> Int {
        var low = 0
        var high = __all.count
        while low < high {
            let middle = (low + high) / 2
            let end = __all[middle].upperBound
            if end < value || after && end == value { low = middle + 1 } else { high = middle }
        }
        return low
    }
    func contains(_ value: Bound) -> Bool {
        let k = __first(value, after: true)
        return k < __all.count && __all[k].lowerBound <= value
    }
    mutating func insert(contentsOf range: Range<Bound>) {
        if range.isEmpty { return }
        let from = __first(range.lowerBound, after: false)
        var to = from
        var low = range.lowerBound
        var high = range.upperBound
        while to < __all.count && __all[to].lowerBound <= range.upperBound {
            if __all[to].lowerBound < low { low = __all[to].lowerBound }
            if high < __all[to].upperBound { high = __all[to].upperBound }
            to += 1
        }
        __all.replaceSubrange(from..<to, with: [low..<high])
    }
    mutating func remove(contentsOf range: Range<Bound>) {
        if range.isEmpty { return }
        let from = __first(range.lowerBound, after: true)
        var to = from
        var left: [Range<Bound>] = []
        while to < __all.count && __all[to].lowerBound < range.upperBound {
            let r = __all[to]
            if r.lowerBound < range.lowerBound { left.append(r.lowerBound..<range.lowerBound) }
            if range.upperBound < r.upperBound { left.append(range.upperBound..<r.upperBound) }
            to += 1
        }
        __all.replaceSubrange(from..<to, with: left)
    }
    @discardableResult mutating func insert<C: Collection>(_ index: Bound, within collection: C) -> Bool
    where C.Index == Bound {
        if contains(index) { return false }
        insert(contentsOf: index..<collection.index(after: index))
        return true
    }
    mutating func remove<C: Collection>(_ index: Bound, within collection: C) where C.Index == Bound {
        remove(contentsOf: index..<collection.index(after: index))
    }
    static func == (a: RangeSet<Bound>, b: RangeSet<Bound>) -> Bool { return a.__all == b.__all }

    mutating func formUnion(_ other: RangeSet<Bound>) { for r in other.__all { insert(contentsOf: r) } }
    mutating func subtract(_ other: RangeSet<Bound>) { for r in other.__all { remove(contentsOf: r) } }
    mutating func formIntersection(_ other: RangeSet<Bound>) { self = intersection(other) }
    mutating func formSymmetricDifference(_ other: RangeSet<Bound>) { self = symmetricDifference(other) }
    func union(_ other: RangeSet<Bound>) -> RangeSet<Bound> {
        var out = self
        out.formUnion(other)
        return out
    }
    func subtracting(_ other: RangeSet<Bound>) -> RangeSet<Bound> {
        var out = self
        out.subtract(other)
        return out
    }
    func intersection(_ other: RangeSet<Bound>) -> RangeSet<Bound> {
        var out = RangeSet<Bound>()
        var i = 0
        var j = 0
        while i < __all.count && j < other.__all.count {
            let a = __all[i]
            let b = other.__all[j]
            let low = a.lowerBound < b.lowerBound ? b.lowerBound : a.lowerBound
            let high = a.upperBound < b.upperBound ? a.upperBound : b.upperBound
            if low < high { out.__all.append(low..<high) }
            if a.upperBound < b.upperBound { i += 1 } else { j += 1 }
        }
        return out
    }
    func symmetricDifference(_ other: RangeSet<Bound>) -> RangeSet<Bound> {
        return union(other).subtracting(intersection(other))
    }
    func isSubset(of other: RangeSet<Bound>) -> Bool { return intersection(other) == self }
    func isSuperset(of other: RangeSet<Bound>) -> Bool { return other.isSubset(of: self) }
    func isStrictSubset(of other: RangeSet<Bound>) -> Bool { return self != other && isSubset(of: other) }
    func isStrictSuperset(of other: RangeSet<Bound>) -> Bool { return other.isStrictSubset(of: self) }
    func isDisjoint(_ other: RangeSet<Bound>) -> Bool { return intersection(other).isEmpty }
}
extension RangeSet: Hashable where Bound: Hashable {
    func hash(into hasher: inout Hasher) { for r in __all { hasher.combine(r.lowerBound); hasher.combine(r.upperBound) } }
}
extension RangeSet: Sendable where Bound: Sendable {}

struct DiscontiguousSlice<Base: Collection>: Sequence, CustomStringConvertible {
    struct Iterator: IteratorProtocol {
        let base: Base
        let all: [Range<Base.Index>]
        var range: Int
        var at: Base.Index
        mutating func next() -> Base.Element? {
            if range == all.count { return nil }
            let x = base[at]
            at = base.index(after: at)
            if at >= all[range].upperBound {
                range += 1
                if range < all.count { at = all[range].lowerBound }
            }
            return x
        }
    }
    func makeIterator() -> Iterator {
        let all = subranges.__all
        return Iterator(base: base, all: all, range: 0, at: all.isEmpty ? base.endIndex : all[0].lowerBound)
    }
    var isEmpty: Bool { return subranges.isEmpty }
    var count: Int {
        var n = 0
        for r in subranges.__all { n += base.distance(from: r.lowerBound, to: r.upperBound) }
        return n
    }
    struct Index: Comparable {
        let __range: Int
        let base: Base.Index
        static func == (a: Index, b: Index) -> Bool { return a.__range == b.__range && a.base == b.base }
        static func < (a: Index, b: Index) -> Bool { return a.__range < b.__range || a.__range == b.__range && a.base < b.base }
    }
    let base: Base
    let subranges: RangeSet<Base.Index>
    var startIndex: Index { return Index(__range: 0, base: subranges.__all.first?.lowerBound ?? base.endIndex) }
    var endIndex: Index { return Index(__range: subranges.__all.count, base: base.endIndex) }
    subscript(i: Index) -> Base.Element { return base[i.base] }
    func index(after i: Index) -> Index {
        let next = base.index(after: i.base)
        if next < subranges.__all[i.__range].upperBound { return Index(__range: i.__range, base: next) }
        let k = i.__range + 1
        return k < subranges.__all.count ? Index(__range: k, base: subranges.__all[k].lowerBound) : endIndex
    }
    var description: String { return "\(Array(self))" }
}
extension Collection {
    subscript(subranges: RangeSet<Index>) -> DiscontiguousSlice<Self> {
        return DiscontiguousSlice(base: self, subranges: subranges)
    }
    func indices(where test: (Element) throws -> Bool) rethrows -> RangeSet<Index> {
        var out = RangeSet<Index>()
        var i = startIndex
        while i != endIndex {
            let next = index(after: i)
            if try test(self[i]) { out.insert(contentsOf: i..<next) }
            i = next
        }
        return out
    }
    func removingSubranges(_ subranges: RangeSet<Index>) -> DiscontiguousSlice<Self> {
        return DiscontiguousSlice(base: self, subranges: RangeSet(startIndex..<endIndex).subtracting(subranges))
    }
}
extension Collection where Element: Equatable {
    func indices(of element: Element) -> RangeSet<Index> { return indices(where: { $0 == element }) }
}
extension Array {
    mutating func removeSubranges(_ subranges: RangeSet<Int>) { self = Array(removingSubranges(subranges)) }
    // The elements at `subranges`, moved to before the one at `place`.
    @discardableResult mutating func moveSubranges(_ subranges: RangeSet<Int>, to place: Int) -> Range<Int> {
        var before: [Element] = []
        var moved: [Element] = []
        var after: [Element] = []
        for i in 0..<count {
            if subranges.contains(i) { moved.append(self[i]) } else if i < place { before.append(self[i]) } else { after.append(self[i]) }
        }
        self = before + moved + after
        return before.count..<before.count + moved.count
    }
}
