// expect-error: 9:9: cannot assign to property: 'v' is a 'let' constant
class B {
    let v: Int
    init() { v = 1 }
}
class D: B {
    override init() {
        super.init()
        v = 2
    }
}
print(D().v)
