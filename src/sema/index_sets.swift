// Foundation's `IndexSet`, for the programs that name one.

struct IndexSet: Hashable, Sendable, BidirectionalCollection, SetAlgebra, ExpressibleByArrayLiteral, CustomStringConvertible {
    // In order, with gaps between them.
    var __ranges: [Range<Int>] = []

    init() {}
    init(integer: Int) { __ranges = [integer..<integer + 1] }
    init(integersIn range: Range<Int>) { __ranges = range.isEmpty ? [] : [range] }
    init(integersIn range: ClosedRange<Int>) { __ranges = [range.lowerBound..<range.upperBound + 1] }
    init(arrayLiteral elements: Int...) {
        for x in elements { insert(x) }
    }
    init<S: Sequence>(_ elements: S) where S.Element == Int {
        for x in elements { insert(x) }
    }

    struct Index: Comparable, Hashable, Sendable {
        var range: Int
        var offset: Int
        static func < (a: Index, b: Index) -> Bool { a.range == b.range ? a.offset < b.offset : a.range < b.range }
    }

    var startIndex: Index { Index(range: 0, offset: 0) }
    var endIndex: Index { Index(range: __ranges.count, offset: 0) }
    subscript(position: Index) -> Int { __ranges[position.range].lowerBound + position.offset }
    func index(after i: Index) -> Index {
        i.offset + 1 < __ranges[i.range].count
            ? Index(range: i.range, offset: i.offset + 1) : Index(range: i.range + 1, offset: 0)
    }
    func index(before i: Index) -> Index {
        i.offset > 0
            ? Index(range: i.range, offset: i.offset - 1)
            : Index(range: i.range - 1, offset: __ranges[i.range - 1].count - 1)
    }

    var count: Int { __ranges.reduce(0) { $0 + $1.count } }
    var isEmpty: Bool { __ranges.isEmpty }
    var first: Int? { __ranges.first?.lowerBound }
    var last: Int? { __ranges.last.map { $0.upperBound - 1 } }
    var rangeView: [Range<Int>] { __ranges }
    var description: String { "\(count) indexes" }

    // Where the first range that ends at `x` or later is.
    func __find(_ x: Int) -> Int {
        var lo = 0
        var hi = __ranges.count
        while lo < hi {
            let mid = (lo + hi) / 2
            if __ranges[mid].upperBound < x {
                lo = mid + 1
            } else {
                hi = mid
            }
        }
        return lo
    }

    func contains(_ integer: Int) -> Bool {
        var k = __find(integer)
        if k < __ranges.count && __ranges[k].upperBound == integer {
            k += 1
        }
        return k < __ranges.count && __ranges[k].contains(integer)
    }

    func contains(integersIn range: Range<Int>) -> Bool {
        range.isEmpty || __ranges.contains { $0.lowerBound <= range.lowerBound && range.upperBound <= $0.upperBound }
    }

    func contains(integersIn range: ClosedRange<Int>) -> Bool {
        contains(integersIn: range.lowerBound..<range.upperBound + 1)
    }

    func contains(integersIn indexSet: IndexSet) -> Bool {
        indexSet.__ranges.allSatisfy { contains(integersIn: $0) }
    }

    func intersects(integersIn range: Range<Int>) -> Bool { __ranges.contains { $0.overlaps(range) } }

    mutating func insert(integersIn range: Range<Int>) {
        if range.isEmpty {
            return
        }
        let from = __find(range.lowerBound)
        var to = from
        var made = range
        while to < __ranges.count && __ranges[to].lowerBound <= range.upperBound {
            made = min(made.lowerBound, __ranges[to].lowerBound)..<max(made.upperBound, __ranges[to].upperBound)
            to += 1
        }
        __ranges.replaceSubrange(from..<to, with: [made])
    }

    mutating func insert(integersIn range: ClosedRange<Int>) {
        insert(integersIn: range.lowerBound..<range.upperBound + 1)
    }

    @discardableResult
    mutating func insert(_ integer: Int) -> (inserted: Bool, memberAfterInsert: Int) {
        if contains(integer) {
            return (false, integer)
        }
        insert(integersIn: integer..<integer + 1)
        return (true, integer)
    }

    @discardableResult
    mutating func update(with integer: Int) -> Int? { insert(integer).inserted ? nil : integer }

    mutating func remove(integersIn range: Range<Int>) {
        if range.isEmpty {
            return
        }
        var kept: [Range<Int>] = []
        for r in __ranges {
            if r.lowerBound < range.lowerBound {
                kept.append(r.lowerBound..<min(r.upperBound, range.lowerBound))
            }
            if r.upperBound > range.upperBound {
                kept.append(max(r.lowerBound, range.upperBound)..<r.upperBound)
            }
        }
        __ranges = kept
    }

    mutating func remove(integersIn range: ClosedRange<Int>) {
        remove(integersIn: range.lowerBound..<range.upperBound + 1)
    }

    @discardableResult
    mutating func remove(_ integer: Int) -> Int? {
        if !contains(integer) {
            return nil
        }
        remove(integersIn: integer..<integer + 1)
        return integer
    }

    mutating func removeAll() { __ranges = [] }

    mutating func formUnion(_ other: IndexSet) {
        for r in other.__ranges { insert(integersIn: r) }
    }
    mutating func formIntersection(_ other: IndexSet) { self = intersection(other) }
    mutating func formSymmetricDifference(_ other: IndexSet) { self = symmetricDifference(other) }
    func union(_ other: IndexSet) -> IndexSet {
        var made = self
        made.formUnion(other)
        return made
    }
    func subtracting(_ other: IndexSet) -> IndexSet {
        var made = self
        for r in other.__ranges { made.remove(integersIn: r) }
        return made
    }
    mutating func subtract(_ other: IndexSet) { self = subtracting(other) }
    func intersection(_ other: IndexSet) -> IndexSet { subtracting(subtracting(other)) }
    func symmetricDifference(_ other: IndexSet) -> IndexSet {
        subtracting(other).union(other.subtracting(self))
    }

    func integerGreaterThan(_ integer: Int) -> Int? { first { $0 > integer } }
    func integerLessThan(_ integer: Int) -> Int? { last { $0 < integer } }
    func integerGreaterThanOrEqualTo(_ integer: Int) -> Int? { first { $0 >= integer } }
    func integerLessThanOrEqualTo(_ integer: Int) -> Int? { last { $0 <= integer } }
    func count(in range: Range<Int>) -> Int { __ranges.reduce(0) { $0 + $1.clamped(to: range).count } }
}
