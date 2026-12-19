let a = [1, 2]
a.append(3)
// expect-error: 2:1: cannot use mutating member on immutable value: 'a' is a 'let' constant
