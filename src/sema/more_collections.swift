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
