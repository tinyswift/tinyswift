// expect-error: 6:9: 'self' used in method call 'show' before all stored properties are initialized
class D { var v = 1 }
class C {
    let d: D
    init() {
        show()
        d = D()
    }
    func show() { print(d.v) }
}
_ = C()
