// expect-error: 10:3: cannot use mutating member 'bump' on an 'any' value yet
protocol M {
    mutating func bump()
}
struct C: M {
    var n = 0
    mutating func bump() { n += 1 }
}
var m: any M = C()
m.bump()
