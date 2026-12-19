// expect-error: 5:16: reference to generic type 'Box' requires arguments in <...>
struct Box<T> {
    var value: T
}
func open(_ b: Box) {
}
