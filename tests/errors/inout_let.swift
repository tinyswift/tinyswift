// expect-error: 4:6: cannot pass immutable value: 'x' is a 'let' constant
func inc(_ a: inout Int) { a += 1 }
let x = 1
inc(&x)
