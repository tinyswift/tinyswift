class A {
    let x: Int
    init(x: Int) {
        self.x = x
    }
}
class B: A {
    init() {
        print("no super")
    }
}
// expect-error: 8:5: 'super.init' isn't called on all paths before returning from initializer
