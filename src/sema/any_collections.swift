// `any Collection<Element>` (see `any_collections.rs`). Its positions are
// counted from the start.
struct __AnyCollection<Element>: RandomAccessCollection, CustomStringConvertible {
    typealias Index = Int
    let __make: () -> __AnyElements<Element>
    let __count: () -> Int
    let __at: (Int) -> Element
    let __show: () -> String
    init<C: Collection>(__of base: C, __as element: @escaping (C.Element) -> Element) {
        __make = { __AnyElements(__of: base.makeIterator(), __as: element) }
        __count = { base.count }
        __at = { i in element(base[base.index(base.startIndex, offsetBy: i)]) }
        __show = { String(describing: base) }
    }
    var startIndex: Int { 0 }
    var endIndex: Int { __count() }
    var count: Int { __count() }
    subscript(i: Int) -> Element { __at(i) }
    func makeIterator() -> __AnyElements<Element> { __make() }
    var description: String { __show() }
}
