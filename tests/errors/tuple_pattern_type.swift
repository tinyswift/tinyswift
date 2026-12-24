// expect-error: 2:29: cannot convert value of type '(Int, Int)' to type '(Int, String)' in coercion
let (a, b): (Int, String) = (1, 2)
print(a, b)
