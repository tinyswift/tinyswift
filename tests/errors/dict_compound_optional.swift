var d = ["a": 1]
d["a"] += 1
// expect-error: 2:1: binary operator '+=' cannot be applied to type 'Int?'
