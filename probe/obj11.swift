actor A { var xs = [1, 2]
  func go() { var s = xs.mutableSpan; s[0] = 3; print(xs) } }
let a = A()
await a.go()
