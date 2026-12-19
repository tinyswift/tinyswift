struct P { var x: Int }
let p = P(x: 1)
p.x = 2
// expect-error: 3:1: cannot assign to property: 'p' is a 'let' constant
