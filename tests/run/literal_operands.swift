// Expressions of literals take their type from the other operand.
struct R { func load() -> UInt32 { return 7 } }
let r = R()
print(r.load() & 1 << 2 == 0)
print(r.load() & (1 << 5 | 1 << 8) != (1 << 5 | 1 << 8))
let u: UInt32 = 3
print(u & (1 << 5 | 1 << 8), u & 1 << 1 == 2, u + (1 + 2))
print(u ^ (1 | 4), Double(2) * (1 + 2), 1.5 + (2 * 3), u % (7 - 5))
let o: UInt32? = 5
print(o == (1 | 4), (1 << 3) + u, [u, 1 + 2], u & ~(1 << 1))
var small: UInt8 = 200
small = small & (0xF0 | 1)
print(small, (1 + 2) == u)
for i in (1 + 1)..<u { print(i) }
