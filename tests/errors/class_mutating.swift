class A {
    var x = 0
    mutating func f() {}
}
// expect-error: 3:5: 'mutating' is not valid on methods in classes
