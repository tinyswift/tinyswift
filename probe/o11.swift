class C { var xs = [1, 2, 3] }
func fill(_ s: inout MutableSpan<Int>) { s[0] = 0 }
func sum(_ s: Span<Int>) -> Int { s[0] + s[1] }
func f() { let c = C(); for i in 0..<2 { var s = c.xs.mutableSpan; s[i] = 5; fill(&s) }; print(c.xs, sum(c.xs.span)) 
  if c.xs.count > 2 { var t = c.xs.mutableSpan; t.swapAt(0, 1) }; print(c.xs) }
f()
