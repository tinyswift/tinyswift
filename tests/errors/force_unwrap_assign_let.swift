// expect-error: 3:1: cannot assign through subscript: 'm' is a 'let' constant
let m: [String: Int] = ["a": 1]
m["a"]! = 2
