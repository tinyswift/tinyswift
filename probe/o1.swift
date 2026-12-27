final class C { var xs = [1, 2, 3]
  func g() { var s = xs.mutableSpan; s[0] = 9; s[1] = 8; print(xs) }
  func h() { let s = xs.span; print(s[0], s[1]) }
  func k() { var s = self.xs.mutableSpan; s[0] = 5; print(s.count) }
}
let c = C(); c.g(); c.h(); c.k()
