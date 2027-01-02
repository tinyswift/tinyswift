// `Collection` and the protocols that refine it, for programs that name one
// (`Program::collections`). Arrays, strings and the library's own sequences
// conform to them, but have members of their own (`members.swift`).
protocol Collection: Sequence {
    associatedtype Element
    associatedtype Index: Comparable
    associatedtype SubSequence: Collection = Slice<Self>
    where SubSequence.Element == Element, SubSequence.Index == Index, SubSequence.SubSequence == SubSequence
    associatedtype Indices: Sequence = DefaultIndices<Self> where Indices.Element == Index
    var startIndex: Index { get }
    var endIndex: Index { get }
    var isEmpty: Bool { get }
    var count: Int { get }
    var indices: Indices { get }
    subscript(position: Index) -> Element { get }
    subscript(bounds: Range<Index>) -> SubSequence { get }
    func index(after i: Index) -> Index
    func index(_ i: Index, offsetBy distance: Int) -> Index
    func index(_ i: Index, offsetBy distance: Int, limitedBy limit: Index) -> Index?
    func distance(from start: Index, to end: Index) -> Int
    func formIndex(after i: inout Index)
}
protocol BidirectionalCollection: Collection {
    func index(before i: Index) -> Index
}
protocol RandomAccessCollection: BidirectionalCollection {}
protocol MutableCollection: Collection {
    subscript(position: Index) -> Element { get set }
}
protocol RangeReplaceableCollection: Collection {
    init()
    mutating func replaceSubrange<C: Collection>(_ subrange: Range<Index>, with newElements: C)
    where C.Element == Element
}
protocol StringProtocol: BidirectionalCollection, Comparable, Hashable, CustomStringConvertible,
    ExpressibleByStringInterpolation
where Element == Character, Index == String.Index, SubSequence == Substring {
    var utf8: [UInt8] { get }
    var unicodeScalars: [Unicode.Scalar] { get }
    func uppercased() -> String
    func lowercased() -> String
    func hasPrefix(_ prefix: String) -> Bool
    func hasSuffix(_ suffix: String) -> Bool
}
struct IndexingIterator<Elements: Collection>: IteratorProtocol {
    let __elements: Elements
    var __position: Elements.Index
    mutating func next() -> Elements.Element? {
        if __position == __elements.endIndex {
            return nil
        }
        let x = __elements[__position]
        __position = __elements.index(after: __position)
        return x
    }
}
struct Slice<Base: Collection>: Collection {
    typealias SubSequence = Slice<Base>
    let base: Base
    let startIndex: Base.Index
    let endIndex: Base.Index
    init(base: Base, bounds: Range<Base.Index>) {
        self.base = base
        startIndex = bounds.lowerBound
        endIndex = bounds.upperBound
    }
    subscript(position: Base.Index) -> Base.Element {
        return base[position]
    }
    subscript(bounds: Range<Base.Index>) -> Slice<Base> {
        precondition(bounds.lowerBound >= startIndex, "Out of bounds: range begins before startIndex")
        precondition(bounds.upperBound <= endIndex, "Out of bounds: range ends after endIndex")
        return Slice(base: base, bounds: bounds)
    }
    func index(after i: Base.Index) -> Base.Index {
        return base.index(after: i)
    }
}
extension Slice: BidirectionalCollection where Base: BidirectionalCollection {
    func index(before i: Base.Index) -> Base.Index {
        return base.index(before: i)
    }
}
extension Slice: RandomAccessCollection where Base: RandomAccessCollection {}
struct DefaultIndices<Elements: Collection>: Sequence, IteratorProtocol {
    let __elements: Elements
    var __position: Elements.Index
    mutating func next() -> Elements.Index? {
        if __position == __elements.endIndex {
            return nil
        }
        let i = __position
        __position = __elements.index(after: i)
        return i
    }
    var count: Int {
        return __elements.distance(from: __position, to: __elements.endIndex)
    }
    var isEmpty: Bool {
        return __position == __elements.endIndex
    }
    var first: Elements.Index? {
        return __position == __elements.endIndex ? nil : __position
    }
}
extension DefaultIndices where Elements: BidirectionalCollection {
    var last: Elements.Index? {
        return __position == __elements.endIndex ? nil : __elements.index(before: __elements.endIndex)
    }
}
extension Collection {
    func makeIterator() -> IndexingIterator<Self> {
        return IndexingIterator(__elements: self, __position: startIndex)
    }
    var isEmpty: Bool {
        return startIndex == endIndex
    }
    var count: Int {
        return distance(from: startIndex, to: endIndex)
    }
    var first: Element? {
        return isEmpty ? nil : self[startIndex]
    }
    func formIndex(after i: inout Index) {
        i = index(after: i)
    }
    func index(_ i: Index, offsetBy distance: Int) -> Index {
        precondition(distance >= 0, "Only BidirectionalCollections can be advanced by a negative amount")
        var at = i
        for _ in 0..<distance {
            at = index(after: at)
        }
        return at
    }
    func index(_ i: Index, offsetBy distance: Int, limitedBy limit: Index) -> Index? {
        precondition(distance >= 0, "Only BidirectionalCollections can be advanced by a negative amount")
        var at = i
        for _ in 0..<distance {
            if at == limit {
                return nil
            }
            at = index(after: at)
        }
        return at
    }
    func distance(from start: Index, to end: Index) -> Int {
        precondition(start <= end, "Only BidirectionalCollections can have end come before start")
        var n = 0
        var at = start
        while at != end {
            at = index(after: at)
            n += 1
        }
        return n
    }
    func firstIndex(where test: (Element) throws -> Bool) rethrows -> Index? {
        var i = startIndex
        while i != endIndex {
            if try test(self[i]) {
                return i
            }
            i = index(after: i)
        }
        return nil
    }
    func prefix(upTo end: Index) -> SubSequence {
        return self[startIndex..<end]
    }
    func suffix(from start: Index) -> SubSequence {
        return self[start..<endIndex]
    }
    func prefix(_ maxLength: Int) -> SubSequence {
        precondition(maxLength >= 0, "Can't take a prefix of negative length from a collection")
        return self[startIndex..<(index(startIndex, offsetBy: maxLength, limitedBy: endIndex) ?? endIndex)]
    }
    func dropFirst(_ k: Int = 1) -> SubSequence {
        precondition(k >= 0, "Can't drop a negative number of elements from a collection")
        return self[(index(startIndex, offsetBy: k, limitedBy: endIndex) ?? endIndex)..<endIndex]
    }
    func suffix(_ maxLength: Int) -> SubSequence {
        precondition(maxLength >= 0, "Can't take a suffix of negative length from a collection")
        let n = count
        return self[index(startIndex, offsetBy: n > maxLength ? n - maxLength : 0)..<endIndex]
    }
    func dropLast(_ k: Int = 1) -> SubSequence {
        precondition(k >= 0, "Can't drop a negative number of elements from a collection")
        let n = count
        return self[startIndex..<index(startIndex, offsetBy: n > k ? n - k : 0)]
    }
}
extension Collection where Element: Equatable {
    func firstIndex(of element: Element) -> Index? {
        var i = startIndex
        while i != endIndex {
            if self[i] == element {
                return i
            }
            i = index(after: i)
        }
        return nil
    }
}
extension Collection where SubSequence == Slice<Self> {
    subscript(bounds: Range<Index>) -> Slice<Self> {
        precondition(bounds.lowerBound >= startIndex, "Out of bounds: range begins before startIndex")
        precondition(bounds.upperBound <= endIndex, "Out of bounds: range ends after endIndex")
        return Slice(base: self, bounds: bounds)
    }
}
extension Collection where Indices == DefaultIndices<Self> {
    var indices: DefaultIndices<Self> {
        return DefaultIndices(__elements: self, __position: startIndex)
    }
}
extension BidirectionalCollection {
    var last: Element? {
        return isEmpty ? nil : self[index(before: endIndex)]
    }
    func formIndex(before i: inout Index) {
        i = index(before: i)
    }
    func index(_ i: Index, offsetBy distance: Int) -> Index {
        var at = i
        if distance >= 0 {
            for _ in 0..<distance {
                at = index(after: at)
            }
        } else {
            for _ in distance..<0 {
                at = index(before: at)
            }
        }
        return at
    }
}
extension BidirectionalCollection where Element: Equatable {
    func lastIndex(of element: Element) -> Index? {
        var i = endIndex
        while i != startIndex {
            i = index(before: i)
            if self[i] == element {
                return i
            }
        }
        return nil
    }
}
extension BidirectionalCollection {
    func lastIndex(where test: (Element) throws -> Bool) rethrows -> Index? {
        var i = endIndex
        while i != startIndex {
            i = index(before: i)
            if try test(self[i]) {
                return i
            }
        }
        return nil
    }
    func last(where test: (Element) throws -> Bool) rethrows -> Element? {
        guard let i = try lastIndex(where: test) else {
            return nil
        }
        return self[i]
    }
}
// Integers can be counted: such a collection only needs its bounds.
extension RandomAccessCollection where Index == Int {
    func index(after i: Int) -> Int {
        return i.advanced(by: 1)
    }
    func index(before i: Int) -> Int {
        return i.advanced(by: -1)
    }
    func index(_ i: Int, offsetBy distance: Int) -> Int {
        return i + distance
    }
    func distance(from start: Int, to end: Int) -> Int {
        return end - start
    }
}
extension MutableCollection {
    mutating func swapAt(_ i: Index, _ j: Index) {
        let x = self[i]
        self[i] = self[j]
        self[j] = x
    }
    // Moves what `isAfter` holds for behind the rest, and gives where it starts.
    mutating func partition(by isAfter: (Element) throws -> Bool) rethrows -> Index {
        var to = startIndex
        var i = startIndex
        while i != endIndex {
            if try !isAfter(self[i]) {
                if i != to {
                    swapAt(i, to)
                }
                formIndex(after: &to)
            }
            formIndex(after: &i)
        }
        return to
    }
    mutating func __fill(_ xs: [Element]) {
        var i = startIndex
        for x in xs {
            self[i] = x
            formIndex(after: &i)
        }
    }
}
extension MutableCollection where Self: BidirectionalCollection {
    mutating func reverse() {
        var xs: [Element] = []
        for x in self {
            xs.append(x)
        }
        xs.reverse()
        __fill(xs)
    }
}
extension MutableCollection where Self: RandomAccessCollection {
    mutating func sort(by areInIncreasingOrder: (Element, Element) throws -> Bool) rethrows {
        var xs: [Element] = []
        for x in self {
            xs.append(x)
        }
        try xs.sort(by: areInIncreasingOrder)
        __fill(xs)
    }
}
extension MutableCollection where Self: RandomAccessCollection, Element: Comparable {
    mutating func sort() {
        sort { $0 < $1 }
    }
}
extension RangeReplaceableCollection {
    init<S: Sequence>(_ elements: S) where S.Element == Element {
        self.init()
        append(contentsOf: elements)
    }
    init(repeating repeatedValue: Element, count: Int) {
        self.init()
        for _ in 0..<count {
            append(repeatedValue)
        }
    }
    mutating func append(_ newElement: Element) {
        insert(newElement, at: endIndex)
    }
    mutating func append<S: Sequence>(contentsOf newElements: S) where S.Element == Element {
        for x in newElements {
            append(x)
        }
    }
    mutating func insert(_ newElement: Element, at i: Index) {
        replaceSubrange(i..<i, with: [newElement])
    }
    mutating func insert<C: Collection>(contentsOf newElements: C, at i: Index) where C.Element == Element {
        replaceSubrange(i..<i, with: newElements)
    }
    mutating func remove(at i: Index) -> Element {
        let x = self[i]
        let none: [Element] = []
        replaceSubrange(i..<index(after: i), with: none)
        return x
    }
    mutating func removeSubrange(_ bounds: Range<Index>) {
        let none: [Element] = []
        replaceSubrange(bounds, with: none)
    }
    mutating func removeFirst() -> Element {
        precondition(!isEmpty, "Can't remove first element from an empty collection")
        return remove(at: startIndex)
    }
    mutating func removeFirst(_ k: Int) {
        guard let end = index(startIndex, offsetBy: k, limitedBy: endIndex) else {
            preconditionFailure("Can't remove more items from a collection than it contains")
        }
        removeSubrange(startIndex..<end)
    }
    mutating func removeAll(keepingCapacity: Bool = false) {
        self = Self()
    }
    mutating func removeAll(where shouldBeRemoved: (Element) throws -> Bool) rethrows {
        var kept = Self()
        for x in self {
            if try !shouldBeRemoved(x) {
                kept.append(x)
            }
        }
        self = kept
    }
    mutating func reserveCapacity(_ n: Int) {}
    static func += <S: Sequence>(lhs: inout Self, rhs: S) where S.Element == Element {
        lhs.append(contentsOf: rhs)
    }
    static func + <S: Sequence>(lhs: Self, rhs: S) -> Self where S.Element == Element {
        var all = lhs
        all.append(contentsOf: rhs)
        return all
    }
}
extension RangeReplaceableCollection where Self: BidirectionalCollection {
    mutating func removeLast() -> Element {
        precondition(!isEmpty, "Can't remove last element from an empty collection")
        return remove(at: index(before: endIndex))
    }
    mutating func removeLast(_ k: Int) {
        for _ in 0..<k {
            _ = removeLast()
        }
    }
    mutating func popLast() -> Element? {
        return isEmpty ? nil : removeLast()
    }
}
// `c[i...j]`, `c[i...]`, `c[..<j]`, `c[...j]` and `c[...]`.
func __tsPartThrough<C: Collection>(_ c: C, _ i: C.Index, _ j: C.Index) -> C.SubSequence {
    return c[i..<c.index(after: j)]
}
func __tsPartFrom<C: Collection>(_ c: C, _ i: C.Index) -> C.SubSequence {
    return c[i..<c.endIndex]
}
func __tsPartUpTo<C: Collection>(_ c: C, _ j: C.Index) -> C.SubSequence {
    return c[c.startIndex..<j]
}
func __tsPartUpThrough<C: Collection>(_ c: C, _ j: C.Index) -> C.SubSequence {
    return c[c.startIndex..<c.index(after: j)]
}
func __tsPart<C: Collection>(_ c: C) -> C.SubSequence {
    return c[c.startIndex..<c.endIndex]
}
extension Range: Collection, BidirectionalCollection, RandomAccessCollection where Bound: __Integer {
    typealias SubSequence = Range<Bound>
    typealias Indices = Range<Bound>
}
extension ClosedRange: Collection, BidirectionalCollection, RandomAccessCollection where Bound: __Integer {
    typealias SubSequence = Range<Bound>
    typealias Indices = Range<Bound>
    subscript(position: Bound) -> Bound {
        precondition(contains(position), "Index out of range")
        return position
    }
    subscript(bounds: Range<Bound>) -> Range<Bound> {
        return bounds
    }
    func index(after i: Bound) -> Bound {
        return i.advanced(by: 1)
    }
    func index(before i: Bound) -> Bound {
        return i.advanced(by: -1)
    }
}
extension ArraySlice: RandomAccessCollection {
    typealias SubSequence = ArraySlice<Element>
}
extension ArraySlice: MutableCollection {}
extension ArraySlice: RangeReplaceableCollection {
    mutating func replaceSubrange<C: Collection>(_ bounds: Range<Int>, with newElements: C) where C.Element == Element {
        __replace(bounds.lowerBound, bounds.upperBound, Array(newElements))
    }
}
extension Substring: StringProtocol, RangeReplaceableCollection {
    typealias SubSequence = Substring
    typealias Indices = [String.Index]
    var utf8: [UInt8] {
        return description.utf8
    }
    var unicodeScalars: [Unicode.Scalar] {
        return description.unicodeScalars
    }
    func uppercased() -> String {
        return __Text_uppercased(description)
    }
    func lowercased() -> String {
        return __Text_lowercased(description)
    }
    func hasPrefix(_ prefix: String) -> Bool {
        return description.hasPrefix(prefix)
    }
    func hasSuffix(_ suffix: String) -> Bool {
        return description.hasSuffix(suffix)
    }
    mutating func replaceSubrange<C: Collection>(_ subrange: Range<String.Index>, with newElements: C)
    where C.Element == Character {
        var text = ""
        for c in newElements {
            text.append(c)
        }
        replaceSubrange(subrange, with: text)
    }
}
// The elements in the order that a loop has, and which of them.
struct __SetIndex<Element: Hashable>: Comparable {
    let __items: [Element]
    let __at: Int
    static func == (a: __SetIndex<Element>, b: __SetIndex<Element>) -> Bool {
        return a.__at == b.__at
    }
    static func < (a: __SetIndex<Element>, b: __SetIndex<Element>) -> Bool {
        return a.__at < b.__at
    }
}
extension Set: Collection {
    typealias Index = __SetIndex<Element>
    var startIndex: __SetIndex<Element> {
        return __SetIndex(__items: Array(self), __at: 0)
    }
    var endIndex: __SetIndex<Element> {
        return __SetIndex(__items: [], __at: count)
    }
    subscript(position: __SetIndex<Element>) -> Element {
        return position.__items[position.__at]
    }
    func index(after i: __SetIndex<Element>) -> __SetIndex<Element> {
        return __SetIndex(__items: i.__items, __at: i.__at + 1)
    }
    @discardableResult
    mutating func remove(at position: __SetIndex<Element>) -> Element {
        guard let old = remove(self[position]) else {
            fatalError("Attempting to access Set elements using an invalid index")
        }
        return old
    }
}
// The same for a dictionary.
struct __DictionaryIndex<Key: Hashable, Value>: Comparable {
    let __items: [(key: Key, value: Value)]
    let __at: Int
    static func == (a: __DictionaryIndex<Key, Value>, b: __DictionaryIndex<Key, Value>) -> Bool {
        return a.__at == b.__at
    }
    static func < (a: __DictionaryIndex<Key, Value>, b: __DictionaryIndex<Key, Value>) -> Bool {
        return a.__at < b.__at
    }
}
extension Dictionary: Collection {
    typealias Index = __DictionaryIndex<Key, Value>
    var startIndex: __DictionaryIndex<Key, Value> {
        return __DictionaryIndex(__items: Array(self), __at: 0)
    }
    var endIndex: __DictionaryIndex<Key, Value> {
        return __DictionaryIndex(__items: [], __at: count)
    }
    subscript(position: __DictionaryIndex<Key, Value>) -> (key: Key, value: Value) {
        return position.__items[position.__at]
    }
    func index(after i: __DictionaryIndex<Key, Value>) -> __DictionaryIndex<Key, Value> {
        return __DictionaryIndex(__items: i.__items, __at: i.__at + 1)
    }
    func makeIterator() -> __SliceIterator<(key: Key, value: Value)> {
        return __Dictionary_makeIterator(self)
    }
    func index(forKey key: Key) -> __DictionaryIndex<Key, Value>? {
        let items = Array(self)
        for k in 0..<items.count where items[k].key == key {
            return __DictionaryIndex(__items: items, __at: k)
        }
        return nil
    }
    @discardableResult
    mutating func remove(at i: __DictionaryIndex<Key, Value>) -> (key: Key, value: Value) {
        let item = self[i]
        precondition(
            removeValue(forKey: item.key) != nil, "Attempting to access Dictionary elements using an invalid Index")
        return item
    }
}
extension RangeExpression {
    func relative<C: Collection>(to collection: C) -> Range<Bound> where C.Index == Bound {
        return __within(collection.startIndex, collection.endIndex) { collection.index(after: $0) }
    }
}
extension Collection {
    func prefix(while test: (Element) throws -> Bool) rethrows -> SubSequence {
        var i = startIndex
        while i != endIndex, try test(self[i]) {
            i = index(after: i)
        }
        return self[startIndex..<i]
    }
    func drop(while test: (Element) throws -> Bool) rethrows -> SubSequence {
        var i = startIndex
        while i != endIndex, try test(self[i]) {
            i = index(after: i)
        }
        return self[i..<endIndex]
    }
    func split(
        maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true,
        whereSeparator isSeparator: (Element) throws -> Bool
    ) rethrows -> [SubSequence] {
        precondition(maxSplits >= 0, "Must take zero or more splits")
        var out: [SubSequence] = []
        var start = startIndex
        var i = startIndex
        while i != endIndex && out.count < maxSplits {
            let after = index(after: i)
            if try isSeparator(self[i]) {
                if i != start || !omittingEmptySubsequences {
                    out.append(self[start..<i])
                }
                start = after
            }
            i = after
        }
        if start != endIndex || !omittingEmptySubsequences {
            out.append(self[start..<endIndex])
        }
        return out
    }
}
extension Collection where Element: Equatable {
    func split(
        separator: Element, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [SubSequence] {
        return split(
            maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences,
            whereSeparator: { (x: Element) -> Bool in x == separator })
    }
}
