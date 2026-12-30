class B: A<Missing> {}
class A<T> {}
// expect-error: 1:12: cannot find type 'Missing' in scope
