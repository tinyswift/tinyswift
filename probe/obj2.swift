class C { var xs = [1, 2, 3] 
  func g() { var s = xs.mutableSpan; s[0] = 9; print(xs) }
}
func f() {
    let c = C()
    var s = c.xs.mutableSpan
    s[0] = 10
    print(c.xs)
    c.g()
}
f()
