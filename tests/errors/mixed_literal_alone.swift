// expect-error: 4:9: heterogeneous collection literal could only be inferred to '[String : Any?]'; add explicit type annotation if this is intentional
let a: [Any] = [1, "a"]
print(a.count, ["a": 1, "b": "c"].count)
let b = ["a": 1, "b": nil, "c": "d"]
