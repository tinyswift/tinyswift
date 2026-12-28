struct S { var a: Int; var k: Int; init(_ xs: [Int]) { a = 1; k = xs.map { $0 + a }.count } }
struct S2 { var a: Int; var k: Int; init(_ xs: [Int]) { a = 1; k = 0; k = xs.map { $0 + a }.count } }
class C { var a: Int; var k: Int; init(_ xs: [Int]) { a = 1; k = xs.map { $0 + self.a }.count } }
class C2 { var a: Int; var k: Int; init(_ xs: [Int]) { a = 1; k = xs.map { [a] in $0 + a }.count } }
class C3 { var a: Int; var f: () -> Int; init() { a = 1; f = { self.a } } }
class C4 { var a: Int; var f: () -> Int; init() { a = 1; f = { 0 }; f = { self.a } } }
class C5 { var a: Int; init() { func h() -> Int { return self.a }; a = 1; print(h()) } }
class C6 { var a: Int; init() { func h() -> Int { return self.a }; a = h() } }
