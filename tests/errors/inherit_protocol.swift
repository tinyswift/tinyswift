// expect-error: 3:7: type 'B' does not conform to protocol 'Equatable'
class A {}
class B: A, Equatable {}
