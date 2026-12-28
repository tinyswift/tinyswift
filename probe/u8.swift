struct S { let a: Int; init() { a = 1; a = 2 } }
struct S2 { let a: Int; init(_ b: Bool) { if b { a = 1 }; a = 2 } }
class C { let a: Int; init() { a = 1; self.a = 2 } }
struct S3 { let a = 1; init() { a = 2 } }
struct S4 { let a: Int; init() { for i in 0..<2 { a = i } } }
class B { let v: Int; init() { v = 1 } }
class D: B { override init() { super.init(); v = 2 } }
class D2: B { let w: Int; override init() { w = 1; super.init(); w = 3 } }
