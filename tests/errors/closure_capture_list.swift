class A {
    func f() -> () -> Void {
        return { [weak self] in print(self == nil) }
    }
}
// expect-error: 3:18: closure capture lists are not supported yet
