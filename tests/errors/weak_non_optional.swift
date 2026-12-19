class A {}
class B {
    weak var a: A
    init(a: A) { self.a = a }
}
// expect-error: 3:10: 'weak' variable should have optional type 'A?'
