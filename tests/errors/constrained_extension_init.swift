// expect-error: 6:7: initializer 'init(two:)' requires that 'S' conform to 'Comparable'
struct S {}
extension Array where Element: Comparable {
    init(two x: Element) { self = [x, x] }
}
print(Array(two: S()).count)
