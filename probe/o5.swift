class C { var xs = [1, 2, 3]
  func grow() { xs.append(4); print(xs.count) }
  func g() { let s = xs.span; print(s[0]); grow() }
  func h() { var s = xs.mutableSpan; s[0] = 4; grow() }
}
C().g()
C().h()
