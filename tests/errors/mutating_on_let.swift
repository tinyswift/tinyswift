struct C {
    var n: Int
    mutating func inc() { n += 1 }
}
let c = C(n: 0)
c.inc()
// expect-error: 6:1: cannot use mutating member on immutable value: 'c' is a 'let' constant
