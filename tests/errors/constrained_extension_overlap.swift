// expect-error: 9:10: choosing between declarations of 'f()' by their constraints is not supported yet
struct Box<T> {
    var t: T
}
extension Box {
    func f() -> Int { 1 }
}
extension Box where T: Comparable {
    func f() -> Int { 2 }
}
print(Box(t: 1).f())
