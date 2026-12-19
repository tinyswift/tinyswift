struct P { var x: Int }
let p: P? = P(x: 1)
print(p.x)
// expect-error: 3:9: value of optional type 'P?' must be unwrapped to refer to member 'x'
