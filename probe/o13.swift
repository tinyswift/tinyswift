final class C { var xs = [1, 2, 3] }
func sum(_ s: Span<Int>) -> Int { s[0] + s[1] }
func f() { let c = C(); print(sum(c.xs.span), c.xs.span[2]); c.xs.append(1) }
f()
