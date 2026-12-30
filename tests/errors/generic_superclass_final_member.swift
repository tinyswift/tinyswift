class A<T> { final var f: Int { 1 }
    func g() {} }
class B: A<Int> { override func g() {}
    override var f: Int { 2 } }
// expect-error: 4:18: property overrides a 'final' property
