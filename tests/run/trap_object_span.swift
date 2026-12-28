// expect-trap: overlapping accesses to 'C.xs', but modification requires exclusive access
// A change of the property while a `MutableSpan` of it is in use.
class C { var xs = [1, 2, 3] }
func fill(_ s: inout MutableSpan<Int>, _ c: C) { s[0] = 0; print(c.xs.count) }
func f(_ c: C) { var s = c.xs.mutableSpan; fill(&s, c) }
f(C())
