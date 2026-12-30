// expect-error: 10:1: cannot use mutating member on immutable value: 'm' is a 'let' constant
protocol M {
    mutating func bump()
}
struct C: M {
    var n = 0
    mutating func bump() { n += 1 }
}
let m: any M = C()
m.bump()
