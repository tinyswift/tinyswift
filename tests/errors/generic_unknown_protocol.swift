// expect-error: 2:14: cannot find type 'Drawable' in scope
func show<T: Drawable>(_ x: T) {
}
