// expect-error: 3:5: initializers in extensions of 'Array' are not supported yet
extension Array {
    init(twice x: Element) { self = [x, x] }
}
