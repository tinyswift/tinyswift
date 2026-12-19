class A {
    weak var n: Int?
}
// expect-error: 2:10: 'weak' may only be applied to class types, not 'Int?'
