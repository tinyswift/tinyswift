struct A<T> {}
class B: A<Int> {}
// expect-error: 2:10: inheritance from non-class type 'A<Int>'
