class A<T> {}
class B: A<Int> {}
let b: A<String> = B()
// expect-error: 3:20: cannot convert value of type 'B' to specified type 'A<String>'
