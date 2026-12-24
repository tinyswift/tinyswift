class A {
    func f() -> () -> Void {
        return { [weak self] in print(self == nil) }
    }
}
// expect-error: 3:19: 'weak' captures are not supported yet
