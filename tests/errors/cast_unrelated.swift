class A {}
class B {}
let a = A()
print(a is B)
// expect-error: 4:7: cast from 'A' to unrelated type 'B' always fails
