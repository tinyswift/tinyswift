// expect-error: 9:7: global function 'same' requires that 'Box<S>' conform to 'Equatable'
struct S {}
struct Box<T> {
    var t: T
}
extension Box: Equatable where T: Equatable {}
func same<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
print(same(Box(t: 1), Box(t: 1)))
print(same(Box(t: S()), Box(t: S())))
