// expect-error: 4:15: overlapping accesses to 'xs'
func swap2(_ a: inout Int, _ b: inout Int) {}
var xs = [1, 2]
swap2(&xs[0], &xs[1])
