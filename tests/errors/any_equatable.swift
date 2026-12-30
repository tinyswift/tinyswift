// expect-error: 3:4: binary operator '==' cannot be applied to two 'any Equatable' operands
let x: any Equatable = 1
if x == x {}
