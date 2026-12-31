// expect-error: 3:5: 'weak' may only be applied to class types, not 'Int?'
struct S {
    weak var a: Int?
}
