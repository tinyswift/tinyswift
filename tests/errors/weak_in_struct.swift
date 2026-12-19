struct S {
    weak var a: Int?
}
// expect-error: 2:5: 'weak' properties are only supported in classes for now
