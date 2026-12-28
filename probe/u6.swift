struct S { var a: Int; init(_ b: Bool) { if b { a = 1 }; print(a); a = 2 } }
struct S2 { var a: Int; init(_ b: Bool) { while a < 3 { a = 1 }; a = 2 } }
struct S3 { var a: Int; init(_ b: Bool) { repeat { a = 1 } while a < 1 } }
struct S4 { var a: Int; init(_ b: Bool) { defer { print(a) }; a = 2 } }
struct S5 { var a: Int; init(_ b: Bool) { defer { print(a) }; if b { return }; a = 2 } }
struct S6 { var a: Int; init() { defer { a = 3 }; print(a) } }
struct S7 { var a: Int; init() { defer { a = 3 } } }
struct S8 { var a: Int; init(_ b: Bool) { for i in 0..<3 { if i == 1 { print(a) }; a = i }; a = 1 } }
