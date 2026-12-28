// expect-error: 7:18: 'self' used in property access 'b' before 'super.init' call
class B { var b = 1 }
class C: B {
    let c: Int
    override init() {
        c = 1
        print(c, b)
        super.init()
    }
}
_ = C()
