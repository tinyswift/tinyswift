enum S { case a(Int) }
let x = S.a(1) == S.a(1)
// expect-error: 2:9: binary operator '==' cannot be applied to two 'S' operands
