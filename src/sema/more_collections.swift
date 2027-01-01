// Collections of the standard library for programs that name one.
struct KeyValuePairs<Key, Value>: RandomAccessCollection, ExpressibleByDictionaryLiteral, CustomStringConvertible,
    CustomDebugStringConvertible
{
    typealias Element = (key: Key, value: Value)
    typealias Index = Int
    let __elements: [(Key, Value)]
    init(dictionaryLiteral elements: (Key, Value)...) {
        __elements = elements
    }
    var startIndex: Int { 0 }
    var endIndex: Int { __elements.count }
    subscript(position: Int) -> (key: Key, value: Value) {
        let e = __elements[position]
        return (key: e.0, value: e.1)
    }
    var description: String {
        if __elements.isEmpty {
            return "[:]"
        }
        return "[" + __elements.map { String(reflecting: $0.0) + ": " + String(reflecting: $0.1) }.joined(separator: ", ") + "]"
    }
    var debugDescription: String { description }
}
struct ContiguousArray<Element>: RandomAccessCollection, MutableCollection, RangeReplaceableCollection,
    ExpressibleByArrayLiteral, CustomStringConvertible, CustomDebugStringConvertible
{
    typealias Index = Int
    typealias SubSequence = ArraySlice<Element>
    var __items: [Element]
    init() {
        __items = []
    }
    init(arrayLiteral elements: Element...) {
        __items = elements
    }
    init<S: Sequence>(_ elements: S) where S.Element == Element {
        __items = Array(elements)
    }
    init(repeating repeatedValue: Element, count: Int) {
        __items = Array(repeating: repeatedValue, count: count)
    }
    var startIndex: Int { 0 }
    var endIndex: Int { __items.count }
    var count: Int { __items.count }
    subscript(position: Int) -> Element {
        get { __items[position] }
        set { __items[position] = newValue }
    }
    subscript(bounds: Range<Int>) -> ArraySlice<Element> { __items[bounds.lowerBound..<bounds.upperBound] }
    mutating func append(_ newElement: Element) {
        __items.append(newElement)
    }
    mutating func reserveCapacity(_ n: Int) {
        __items.reserveCapacity(n)
    }
    mutating func replaceSubrange<C: Collection>(_ subrange: Range<Int>, with newElements: C)
    where C.Element == Element {
        __items.replaceSubrange(subrange.lowerBound..<subrange.upperBound, with: Array(newElements))
    }
    var description: String { "\(__items)" }
    var debugDescription: String { "ContiguousArray(\(__items))" }
}
extension ContiguousArray: Equatable where Element: Equatable {}
extension ContiguousArray: Hashable where Element: Hashable {}
struct CollectionOfOne<Element>: RandomAccessCollection, MutableCollection, CustomDebugStringConvertible {
    typealias Index = Int
    var __element: Element
    init(_ element: Element) { __element = element }
    var startIndex: Int { 0 }
    var endIndex: Int { 1 }
    var count: Int { 1 }
    subscript(position: Int) -> Element {
        get {
            precondition(position == 0, "Index out of range")
            return __element
        }
        set {
            precondition(position == 0, "Index out of range")
            __element = newValue
        }
    }
    var debugDescription: String { "CollectionOfOne(\(String(reflecting: __element)))" }
}
struct Repeated<Element>: RandomAccessCollection {
    typealias Index = Int
    let count: Int
    let repeatedValue: Element
    init(__value: Element, __count: Int) {
        precondition(__count >= 0, "Repetition count should be non-negative")
        repeatedValue = __value
        count = __count
    }
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    subscript(position: Int) -> Element {
        precondition(position >= 0 && position < count, "Index out of range")
        return repeatedValue
    }
}
func repeatElement<T>(_ element: T, count n: Int) -> Repeated<T> {
    return Repeated(__value: element, __count: n)
}

// What changes between two collections (`new.difference(from: old)`): the
// fewest changes, found with Myers's algorithm, the same ones as Swift's.
struct CollectionDifference<ChangeElement>: BidirectionalCollection {
    enum Change {
        case insert(offset: Int, element: ChangeElement, associatedWith: Int?)
        case remove(offset: Int, element: ChangeElement, associatedWith: Int?)
        var __offset: Int {
            switch self {
            case .insert(let o, _, _):
                return o
            case .remove(let o, _, _):
                return o
            }
        }
        var __element: ChangeElement {
            switch self {
            case .insert(_, let e, _):
                return e
            case .remove(_, let e, _):
                return e
            }
        }
        var __other: Int? {
            switch self {
            case .insert(_, _, let a):
                return a
            case .remove(_, _, let a):
                return a
            }
        }
        var __removes: Bool {
            if case .remove = self {
                return true
            }
            return false
        }
    }
    struct Index: Comparable, Hashable {
        let __offset: Int
        static func < (a: Index, b: Index) -> Bool {
            return a.__offset < b.__offset
        }
    }
    let insertions: [Change]
    let removals: [Change]
    init(__sorted changes: [Change]) {
        insertions = changes.filter { !$0.__removes }.sorted { $0.__offset < $1.__offset }
        removals = changes.filter { $0.__removes }.sorted { $0.__offset < $1.__offset }
    }
    init?<C: Collection>(_ changes: C) where C.Element == Change {
        var inserted: [Int: Int] = [:]
        var removed: [Int: Int] = [:]
        var from: [Int: Int] = [:]
        var to: [Int: Int] = [:]
        var all: [Change] = []
        for c in changes {
            let at = c.__offset
            if at < 0 || (c.__removes ? removed[at] : inserted[at]) != nil {
                return nil
            }
            if c.__removes {
                removed[at] = at
            } else {
                inserted[at] = at
            }
            if let other = c.__other {
                if other < 0 || !c.__removes && to[other] != nil {
                    return nil
                }
                if c.__removes {
                    from[at] = other
                } else {
                    to[other] = at
                }
            }
            all.append(c)
        }
        if from != to {
            return nil
        }
        self.init(__sorted: all)
    }
    var startIndex: Index { Index(__offset: 0) }
    var endIndex: Index { Index(__offset: removals.count + insertions.count) }
    func index(after i: Index) -> Index {
        return Index(__offset: i.__offset + 1)
    }
    func index(before i: Index) -> Index {
        return Index(__offset: i.__offset - 1)
    }
    // Removals come first, from the end: applied in this order, each
    // offset is right.
    subscript(i: Index) -> Change {
        let n = removals.count
        return i.__offset < n ? removals[n - 1 - i.__offset] : insertions[i.__offset - n]
    }
    func inverse() -> CollectionDifference<ChangeElement> {
        var all: [Change] = []
        for c in self {
            if c.__removes {
                all.append(.insert(offset: c.__offset, element: c.__element, associatedWith: c.__other))
            } else {
                all.append(.remove(offset: c.__offset, element: c.__element, associatedWith: c.__other))
            }
        }
        return CollectionDifference<ChangeElement>(__sorted: all)
    }
}
extension CollectionDifference.Change: Equatable where ChangeElement: Equatable {}
extension CollectionDifference.Change: Hashable where ChangeElement: Hashable {}
extension CollectionDifference: Equatable where ChangeElement: Equatable {}
extension CollectionDifference: Hashable where ChangeElement: Hashable {}
extension CollectionDifference where ChangeElement: Hashable {
    // An element that is removed once and inserted once has moved.
    func inferringMoves() -> CollectionDifference<ChangeElement> {
        func offsets(_ changes: [Change]) -> [ChangeElement: Int] {
            var all: [ChangeElement: Int] = [:]
            for c in changes {
                all[c.__element] = all[c.__element] == nil ? c.__offset : -1
            }
            return all
        }
        let removed = offsets(removals)
        let inserted = offsets(insertions)
        var all: [Change] = []
        for c in self {
            let e = c.__element
            if let from = removed[e], let to = inserted[e], from >= 0, to >= 0 {
                if c.__removes {
                    all.append(.remove(offset: c.__offset, element: e, associatedWith: to))
                } else {
                    all.append(.insert(offset: c.__offset, element: e, associatedWith: from))
                }
            } else {
                all.append(c)
            }
        }
        return CollectionDifference<ChangeElement>(__sorted: all)
    }
}
func __tsDifference<T>(_ old: [T], _ new: [T], _ same: (T, T) -> Bool) -> CollectionDifference<T> {
    // For each number of changes: how far into `old` one gets on each
    // diagonal, `k` of which is at `size + k`.
    var trace: [[Int]] = []
    let size = old.count + new.count + 1
    var far = [Int](repeating: 0, count: 2 * size + 1)
    var x = 0
    var y = 0
    search: for d in 0...old.count + new.count {
        trace.append(Array(far[size - d - 1...size + d + 1]))
        for k in stride(from: -d, through: d, by: 2) {
            let down = far[size + k + 1]
            let right = far[size + k - 1]
            x = k == -d || k != d && right < down ? down : right + 1
            y = x - k
            while x < old.count && y < new.count && same(old[x], new[y]) {
                x += 1
                y += 1
            }
            far[size + k] = x
            if x >= old.count && y >= new.count {
                break search
            }
        }
    }
    var changes: [CollectionDifference<T>.Change] = []
    x = old.count
    y = new.count
    for d in stride(from: trace.count - 1, to: 0, by: -1) {
        // (Its diagonal `k` is at `d + 1 + k`.)
        let v = trace[d]
        let k = x - y
        let down = k == -d || k != d && v[d + k] < v[d + k + 2]
        x = down ? v[d + k + 2] : v[d + k]
        y = x - (down ? k + 1 : k - 1)
        if down {
            changes.append(.insert(offset: y, element: new[y], associatedWith: nil))
        } else {
            changes.append(.remove(offset: x, element: old[x], associatedWith: nil))
        }
    }
    return CollectionDifference<T>(__sorted: changes)
}
func __tsApplying<T>(_ old: [T], _ d: CollectionDifference<T>) -> [T]? {
    var out: [T] = []
    var next = 0
    var removed = 0
    for c in d.insertions {
        // (What is kept comes before, without what is removed.)
        while out.count < c.__offset {
            if removed < d.removals.count && d.removals[removed].__offset == next {
                removed += 1
            } else if next < old.count {
                out.append(old[next])
            } else {
                return nil
            }
            next += 1
        }
        out.append(c.__element)
    }
    while next < old.count {
        if removed < d.removals.count && d.removals[removed].__offset == next {
            removed += 1
        } else {
            out.append(old[next])
        }
        next += 1
    }
    return removed == d.removals.count ? out : nil
}
func __Array_difference<T: Equatable, C: BidirectionalCollection>(_ new: [T], from old: C) -> CollectionDifference<T>
where C.Element == T {
    return __tsDifference(Array(old), new) { $0 == $1 }
}
func __Array_difference<T, C: BidirectionalCollection>(
    _ new: [T], from old: C, by same: (T, T) -> Bool
) -> CollectionDifference<T> where C.Element == T {
    return __tsDifference(Array(old), new, same)
}
func __Array_applying<T>(_ old: [T], _ d: CollectionDifference<T>) -> [T]? {
    return __tsApplying(old, d)
}
func __String_difference(_ new: String, from old: String) -> CollectionDifference<Character> {
    return __tsDifference(Array(old), Array(new)) { $0 == $1 }
}
func __String_applying(_ old: String, _ d: CollectionDifference<Character>) -> String? {
    guard let all = __tsApplying(Array(old), d) else {
        return nil
    }
    return String(all)
}
