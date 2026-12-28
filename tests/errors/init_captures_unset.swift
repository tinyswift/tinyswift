// expect-error: 7:20: 'self' captured by a closure before all members were initialized
class C {
    var a: Int
    var f: () -> Int
    init() {
        a = 1
        f = { self.a }
    }
}
print(C().f())
