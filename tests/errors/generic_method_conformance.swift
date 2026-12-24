struct Plain {}
struct Checker {
    func same<T: Equatable>(_ a: T, _ b: T) -> Bool {
        return a == b
    }
}
// expect-error: 8:7: instance method 'same' requires that 'Plain' conform to 'Equatable'
print(Checker().same(Plain(), Plain()))
