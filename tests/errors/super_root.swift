class A {
    func f() -> Int {
        return super.f()
    }
}
// expect-error: 3:16: 'super' members cannot be referenced in a root class
