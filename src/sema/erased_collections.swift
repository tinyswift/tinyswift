// Collections that hide which collection they come from.
struct AnyIndex: Comparable, Hashable, Sendable {
    let __at: Int
    static func < (a: AnyIndex, b: AnyIndex) -> Bool { a.__at < b.__at }
}
struct AnyCollection<Element>: Collection {
    typealias Index = AnyIndex
    let __all: [Element]
    init<C: Collection>(_ base: C) where C.Element == Element { __all = Array(base) }
    var startIndex: AnyIndex { AnyIndex(__at: 0) }
    var endIndex: AnyIndex { AnyIndex(__at: __all.count) }
    var count: Int { __all.count }
    func index(after i: AnyIndex) -> AnyIndex { AnyIndex(__at: i.__at + 1) }
    subscript(position: AnyIndex) -> Element { __all[position.__at] }
}
struct AnyBidirectionalCollection<Element>: BidirectionalCollection {
    typealias Index = AnyIndex
    let __all: [Element]
    init<C: BidirectionalCollection>(_ base: C) where C.Element == Element { __all = Array(base) }
    var startIndex: AnyIndex { AnyIndex(__at: 0) }
    var endIndex: AnyIndex { AnyIndex(__at: __all.count) }
    var count: Int { __all.count }
    func index(after i: AnyIndex) -> AnyIndex { AnyIndex(__at: i.__at + 1) }
    func index(before i: AnyIndex) -> AnyIndex { AnyIndex(__at: i.__at - 1) }
    subscript(position: AnyIndex) -> Element { __all[position.__at] }
}
struct AnyRandomAccessCollection<Element>: RandomAccessCollection {
    typealias Index = AnyIndex
    let __all: [Element]
    init<C: RandomAccessCollection>(_ base: C) where C.Element == Element { __all = Array(base) }
    var startIndex: AnyIndex { AnyIndex(__at: 0) }
    var endIndex: AnyIndex { AnyIndex(__at: __all.count) }
    var count: Int { __all.count }
    func index(after i: AnyIndex) -> AnyIndex { AnyIndex(__at: i.__at + 1) }
    func index(before i: AnyIndex) -> AnyIndex { AnyIndex(__at: i.__at - 1) }
    func index(_ i: AnyIndex, offsetBy n: Int) -> AnyIndex { AnyIndex(__at: i.__at + n) }
    func distance(from a: AnyIndex, to b: AnyIndex) -> Int { b.__at - a.__at }
    subscript(position: AnyIndex) -> Element { __all[position.__at] }
}
