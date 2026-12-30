class A {
    init() {}
    func f() -> Self {
        Self()
    }
}
// expect-error: 4:9: constructing an object of class type 'Self' with a metatype value must use a 'required' initializer
