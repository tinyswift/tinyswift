// expect-error: 2:11: invalid redeclaration of 'T'
func f<T, T>(_ x: T) {
}
