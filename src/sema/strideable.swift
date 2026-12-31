// `Strideable`, for programs with types of their own that conform to it
// (`STRIDEABLE` in stdlib.rs).
protocol Strideable: Comparable {
    associatedtype Stride: SignedNumeric, Comparable
    func distance(to other: Self) -> Stride
    func advanced(by n: Stride) -> Self
}
extension Strideable {
    static func < (x: Self, y: Self) -> Bool {
        return x.distance(to: y) > 0
    }
    static func == (x: Self, y: Self) -> Bool {
        return x.distance(to: y) == 0
    }
}
struct __Strides<Element: Strideable>: Sequence {
    let _start: Element
    let _end: Element
    let _stride: Element.Stride
    let _closed: Bool
    func makeIterator() -> __StridesIterator<Element> {
        return __StridesIterator<Element>(_next: _start, _end: _end, _stride: _stride, _closed: _closed, _done: false)
    }
}
struct __StridesIterator<Element: Strideable>: IteratorProtocol {
    var _next: Element
    let _end: Element
    let _stride: Element.Stride
    let _closed: Bool
    var _done: Bool
    mutating func next() -> Element? {
        if _done {
            return nil
        }
        let v = _next
        if _stride > 0 ? v >= _end : v <= _end {
            _done = true
            return _closed && v == _end ? v : nil
        }
        _next = v.advanced(by: _stride)
        return v
    }
}
func stride<T: Strideable>(from start: T, to end: T, by stride: T.Stride) -> __Strides<T> {
    precondition(stride != 0, "Stride size must not be zero")
    return __Strides<T>(_start: start, _end: end, _stride: stride, _closed: false)
}
func stride<T: Strideable>(from start: T, through end: T, by stride: T.Stride) -> __Strides<T> {
    precondition(stride != 0, "Stride size must not be zero")
    return __Strides<T>(_start: start, _end: end, _stride: stride, _closed: true)
}
