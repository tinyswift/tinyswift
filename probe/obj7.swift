final class C { var xs = [1, 2, 3] }
func fill(_ s: inout MutableSpan<Int>, _ c: C) { print(c.xs.count); s[0] = 0 }
func f() {
    let c = C()
    do {
      var s = c.xs.mutableSpan
      s.update(repeating: 4)
    }
    var t = c.xs.mutableSpan
    fill(&t, c)
}
f()
