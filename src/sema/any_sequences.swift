// `any Sequence<Element>` and `any IteratorProtocol<Element>` (see
// `any_collections.rs`).
struct __AnyElements<Element>: IteratorProtocol, CustomStringConvertible {
    let __next: () -> Element?
    let __show: () -> String
    init(__next: @escaping () -> Element?, __show: @escaping () -> String) {
        self.__next = __next
        self.__show = __show
    }
    init<I: IteratorProtocol>(__of base: I, __as element: @escaping (I.Element) -> Element) {
        var base = base
        __next = {
            guard let x = base.next() else {
                return nil
            }
            return element(x)
        }
        __show = { String(describing: base) }
    }
    func next() -> Element? { __next() }
    var description: String { __show() }
}
struct __AnySequence<Element>: Sequence, CustomStringConvertible {
    let __make: () -> __AnyElements<Element>
    let __show: () -> String
    init<S: Sequence>(__of base: S, __as element: @escaping (S.Element) -> Element) {
        __make = { __AnyElements(__of: base.makeIterator(), __as: element) }
        __show = { String(describing: base) }
    }
    func makeIterator() -> __AnyElements<Element> { __make() }
    var description: String { __show() }
}
