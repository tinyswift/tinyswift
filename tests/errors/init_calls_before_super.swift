// expect-error: 10:14: 'self' used in method call 'f' before 'super.init' call
class B {
    var b = 1
    func f() { print(b) }
}
class C: B {
    let c: Int
    override init() {
        c = 1
        self.f()
        super.init()
    }
}
_ = C()
