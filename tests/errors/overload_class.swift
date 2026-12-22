class C {
    func f(_ x: Int) {}
    func f(_ x: String) {}
}
// expect-error: 3:10: overloading 'f(_:)' by parameter type is not supported in classes yet
