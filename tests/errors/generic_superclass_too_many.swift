class A<T> {}
class B: A<Int, Int> {}
// expect-error: 2:10: generic type 'A' specialized with too many type parameters (got 2, but expected 1)
