class B { var b = 1; func f() {} }
class C: B { var c: Int; var e: Int; override init() { c = 1; print(c); print(b); e = 2; super.init() } }
class C2: B { var c: Int; override init() { c = 1; f(); super.init() } }
class C3: B { var c: Int; override init() { c = 1; self.b = 3; super.init() } }
class C4: B { var c: Int; var k: Int { return 3 }; override init() { c = k; super.init() } }
class C5: B { var c: Int; override init() { c = 1; g(self); super.init() } }
func g(_ x: B) {}
class C6: B { var c: Int; override init() { f(); c = 1; super.init() } }
