// Literal expressions that reduce starts with.
let a: UInt32 = [1, 2].reduce(~0) { $0 ^ UInt32($1) }
print(a)
let c: Double = [1, 2].reduce(-1) { $0 + Double($1) }
print(c)
let d: UInt32 = ["a"].reduce(1 << 3) { $0 + UInt32($1.count) }
print(d)
let e: Double = [1.5].reduce((1 + 2) * 3) { $0 + $1 }
print(e)
print(a, ~[1].reduce(~0) { $0 ^ $1 })
func f(_ s: String) -> UInt32 { ~s.utf8.reduce(~0) { c, x in c ^ UInt32(x) } }
print(f("ab"))
