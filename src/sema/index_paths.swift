// Foundation's `IndexPath`.
struct IndexPath: Hashable, Comparable, MutableCollection, RandomAccessCollection, CustomStringConvertible,
    ExpressibleByArrayLiteral, Sendable
{
    var indexes: [Int]
    init() { indexes = [] }
    init(indexes: [Int]) { self.indexes = indexes }
    init(index: Int) { indexes = [index] }
    init(arrayLiteral elements: Int...) { indexes = elements }
    var startIndex: Int { 0 }
    var endIndex: Int { indexes.count }
    func index(after i: Int) -> Int { i + 1 }
    func index(before i: Int) -> Int { i - 1 }
    subscript(i: Int) -> Int {
        get { indexes[i] }
        set { indexes[i] = newValue }
    }
    var description: String { "\(indexes)" }
    mutating func append(_ other: Int) { indexes.append(other) }
    mutating func append(_ other: IndexPath) { indexes += other.indexes }
    func appending(_ other: Int) -> IndexPath { IndexPath(indexes: indexes + [other]) }
    func appending(_ other: IndexPath) -> IndexPath { IndexPath(indexes: indexes + other.indexes) }
    func dropLast() -> IndexPath { IndexPath(indexes: Array(indexes.dropLast())) }
    func compare(_ other: IndexPath) -> ComparisonResult {
        self == other ? .orderedSame : self < other ? .orderedAscending : .orderedDescending
    }
    static func < (a: IndexPath, b: IndexPath) -> Bool { a.indexes.lexicographicallyPrecedes(b.indexes) }
    static func + (a: IndexPath, b: IndexPath) -> IndexPath { a.appending(b) }
}
