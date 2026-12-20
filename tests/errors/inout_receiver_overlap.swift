struct Counter {
    var n = 0
    mutating func add(_ other: inout Counter) {
        n += other.n
    }
}
var c = Counter()
c.add(&c)
// expect-error: 8:7: overlapping accesses to 'c'
