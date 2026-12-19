class A: B {}
class B: A {}
// expect-error: 1:7: 'A' inherits from itself
