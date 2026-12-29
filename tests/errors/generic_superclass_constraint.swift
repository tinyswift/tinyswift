class A<T: Equatable> {}
struct S {}
class B: A<S> {}
// expect-error: 3:10: type 'S' does not conform to protocol 'Equatable'
