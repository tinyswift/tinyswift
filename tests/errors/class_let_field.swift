class A {
    let x = 1
}
let a = A()
a.x = 2
// expect-error: 5:3: cannot assign to property: 'x' is a 'let' constant
