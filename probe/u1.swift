class C { var s: String; init() { print(self.s.count); s = "x" } }
struct S { var s: String; let k: Int; init() { print(s.count); s = "x"; k = 1 } }
struct T { var s: String; let k: Int; init() { print(k); s = "x"; print(self.s); k = 1; print(k) } }
