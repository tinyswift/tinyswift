class A<T> {}
class B: A {}
// expect-error: 2:10: reference to generic type 'A' requires arguments in <...>
