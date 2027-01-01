// expect-error: 6:4: cannot pass immutable value: 'r' is a read-only key path
struct P { var tags = [1]; let a = [2] }
func f(_ x: inout [Int]) {}
var p = P()
let r: KeyPath<P, [Int]> = \.tags
f(&p[keyPath: r])
