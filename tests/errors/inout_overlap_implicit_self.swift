// expect-error: 5:30: overlapping accesses to 'self'
struct S {
    var v = 0
    mutating func add(_ o: inout Int) { v += o }
    mutating func go() { add(&v) }
}
