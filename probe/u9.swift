struct S { var a: Int; var b: Int { return a }; static let z = 3; init() { print(b); a = 1 } }
class C { var a: Int; var b: Int { return a }; init() { print(b); a = 1 } }
class C2 { var a: Int; var b: Int { get { return a } set { a = newValue } }; init() { b = 3; a = 1 } }
struct S2 { var a: Int; var b: Int { get { return a } set { a = newValue } }; init() { b = 3; a = 1 } }
struct S3 { var a: Int; var c: Int?; weak var o: C?; init() { print(c ?? 1, o === nil); a = 1 } }
struct S4 { var a: Int; init() { let s = self; a = 1; print(s) } }
class C3 { var a: Int; init() { let s = self; a = 1; print(s) } }
struct S5 { var a: Int; subscript(i: Int) -> Int { return a }; init() { print(self[0]); a = 1 } }
class C4 { var a: Int; subscript(i: Int) -> Int { return a }; init() { print(self[0]); a = 1 } }
struct S6: ~Copyable { var a: Int; var k: Int; init() { a = 1; print(a); show(); k = 2 }; func show() {} }
struct S7 { var t: (Int, Int); init() { t.0 = 1; t.1 = 2 } }
struct S8 { var t: (Int, Int); init() { t.0 = 1; print(t.1); t = (1, 2) } }
struct S9 { var a: Int { didSet { print(oldValue) } }; var k: Int; init() { a = 1; a = 2; k = 1 } }
actor A { var a: Int; init() { show(); a = 1 }; nonisolated func show() {} }
struct G<T> { var v: T; init(_ t: T) { print(v); v = t } }
