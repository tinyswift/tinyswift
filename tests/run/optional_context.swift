// Arithmetic in a context that wants an optional still computes a plain
// value, which then becomes the optional.
let v = 21
let o: Int? = v > 3 ? (v / (((v == 4 ? v : v) & 15) + 1)) : nil
print(o ?? -1)
var w: Int? = nil
w = v &* 2
print(w!)
let m: Int? = v > 3 ? min(v == 1 ? v : 4, v) : nil
let n: Int? = v > 30 ? nil : abs(v - 50)
print(m!, n!)
