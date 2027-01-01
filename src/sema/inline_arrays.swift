// `InlineArray<3, Int>`, an array whose type says how many elements it has.
// (Its elements are on the heap here.)
struct InlineArray<__N: __tsCount, Element>: ExpressibleByArrayLiteral {
    var __items: [Element]
    init(arrayLiteral elements: Element...) {
        __items = elements
        if elements.count != __N.__tsValue {
            fatalError("expected '\(__N.__tsValue)' elements in inline array literal, but got '\(elements.count)'")
        }
    }
    init(repeating value: Element) {
        __items = Array(repeating: value, count: __N.__tsValue)
    }
    init<E: Error>(_ body: (Int) throws(E) -> Element) throws(E) {
        var all: [Element] = []
        all.reserveCapacity(__N.__tsValue)
        for i in 0..<__N.__tsValue {
            all.append(try body(i))
        }
        __items = all
    }
    init<E: Error>(first: Element, next: (Element) throws(E) -> Element) throws(E) {
        var all: [Element] = []
        all.reserveCapacity(__N.__tsValue)
        for i in 0..<__N.__tsValue {
            all.append(i == 0 ? first : try next(all[i - 1]))
        }
        __items = all
    }
    static var count: Int { return __N.__tsValue }
    var count: Int { return __N.__tsValue }
    var isEmpty: Bool { return __N.__tsValue == 0 }
    var startIndex: Int { return 0 }
    var endIndex: Int { return __N.__tsValue }
    var indices: Range<Int> { return 0..<__N.__tsValue }
    func index(after i: Int) -> Int { return i + 1 }
    func index(before i: Int) -> Int { return i - 1 }
    subscript(i: Int) -> Element {
        get { return __items[i] }
        set { __items[i] = newValue }
    }
    subscript(unchecked i: Int) -> Element {
        get { return __items[i] }
        set { __items[i] = newValue }
    }
    mutating func swapAt(_ i: Int, _ j: Int) {
        __items.swapAt(i, j)
    }
    var span: Span<Element> { return __items.span }
}
