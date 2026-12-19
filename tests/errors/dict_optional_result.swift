var d = ["a": 1]
let x: Int = d["a"]
// expect-error: 2:14: value of optional type 'Int?' must be unwrapped to a value of type 'Int'
