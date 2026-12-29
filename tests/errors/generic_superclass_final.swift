final class A<T> {}
class B: A<Int> {}
// expect-error: 2:7: inheritance from a final class 'A'
