class D { var v = 1 }
class C { var d: D; init() { show(); d = D() }
  func show() { print(d.v) } }
class C2 { var d: D; init() { self.show(); d = D() }
  func show() { print(d.v) } }
struct S { var d: D; init() { show(); d = D() }
  func show() { print(d.v) } }
struct S2 { var d: D; var e: D; init() { d = D(); d.v = 3; self.show(); e = D() }
  func show() { print(d.v) } }
struct S3 { var d: D; var e: D; init() { bump(); d = D(); e = D() }
  mutating func bump() { print(d.v) } }
