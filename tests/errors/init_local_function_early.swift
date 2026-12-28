// expect-error: 6:13: 'self' used in method call 'next' before all stored properties are initialized
class C {
    var a: Int
    init() {
        func next() -> Int { return self.a + 1 }
        a = next()
    }
}
print(C().a)
