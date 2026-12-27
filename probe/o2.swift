final class C { var xs = [1, 2, 3] 
  func look() { print(xs.count) }
  func g() { var s = xs.mutableSpan; s[0] = 9; look(); s[1] = 8 }
}
C().g()
