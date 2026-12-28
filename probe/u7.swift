struct S { var a: Int; init(x: Int) { a = x }
  init() { print(a); self.init(x: 1) }
  init(y: Int) { a = 2; self.init(x: 1) }
  init(z: Int) { show(); self.init(x: z); show() }
  init(w: Int) { print(self.a); self = S(x: 1) }
  func show() {} }
enum E { case a, b; init(_ i: Int) { print(self); self = .a }
  init(q: Int) { show(); self = .a }
  func show() {} }
class C { var a: Int; init(x: Int) { a = x }
  convenience init() { print(a); self.init(x: 1) }
  convenience init(y: Int) { show(); self.init(x: 1) }
  func show() {} }
