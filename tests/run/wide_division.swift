// Dividing numbers of twice the width.
let (q, r) = 7.dividingFullWidth((1, 5))
print(q, r)
let (a, b) = UInt8(200).dividingFullWidth((150, 255))
print(a, b)
let (c, d) = Int8(-7).dividingFullWidth((-2, 100))
print(c, d)
let m = UInt64.max.multipliedFullWidth(by: 12345)
print(UInt64.max.dividingFullWidth(m))
