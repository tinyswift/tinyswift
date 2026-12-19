struct P { let x: Int }
var p = P(x: 1)
p.x = 2
// expect-error: 3:3: cannot assign to property: 'x' is a 'let' constant
