let d = ["a": 1]
d["b"] = 2
// expect-error: 2:1: cannot assign through subscript: 'd' is a 'let' constant
