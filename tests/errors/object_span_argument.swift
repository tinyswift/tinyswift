// expect-error: 5:18: a 'MutableSpan' of an object's property must be the initial value of a variable
class C { var xs = [1, 2, 3] }
func first(_ s: borrowing MutableSpan<Int>) -> Int { return s[0] }
let c = C()
print(first(c.xs.mutableSpan))
