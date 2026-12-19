class A {}
class B: A {}
let a: A = B()
let b = a as B
// expect-error: 4:9: cannot convert value of type 'A' to type 'B' in coercion
