let a = [1, 2]
a[0] = 3
// expect-error: 2:1: cannot assign through subscript: 'a' is a 'let' constant
