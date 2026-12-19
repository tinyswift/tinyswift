struct P { var x: Int }
let p = P(x: 1)
print(p.y)
// expect-error: 3:9: value of type 'P' has no member 'y'
