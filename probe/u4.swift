struct S { var a: [Int]; var k: Int; init() { a.append(1); a = [2]; k = 1 } }
struct S2 { var a: Int; var k: Int; init() { a += 1; k = 1 } }
struct P { var x: Int; var y: Int }
struct S3 { var p: P; init() { p.x = 1; p = P(x: 1, y: 2) } }
struct S4 { var p: P; init() { p.x = 1; p.y = 2 } }
struct S5 { var a: [Int]; init() { a[0] = 1; a = [] } }
struct S6 { var a: Int; var b: Int; init() { swap(&a, &b); a = 1; b = 2 } }
