// expect-error: 5:21: cannot find type 'U' in scope
struct Box<T> {
    var t: T
}
extension Box where U: Comparable {
    func f() {}
}
