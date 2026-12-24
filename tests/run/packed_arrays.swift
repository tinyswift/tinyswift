// Arrays of narrow scalars are stored at their natural width in tinyIR.
var flags = [Bool](repeating: false, count: 10)
flags[3] = true
flags.append(true)
var bytes: [UInt8] = [1, 2, 255]
bytes.append(7)
bytes.sort()
let ints: [Int32] = [-5, 70000, 3]
let fs: [Float] = [1.5, -2.25]
let i16: [Int16] = [-300, 300]
print(flags, bytes, ints, fs, i16, ints.reduce(Int32(0), +))
var big = [UInt8]()
for i in 0..<1000 { big.append(UInt8(i % 256)) }
var s = 0
for b in big { s += Int(b) }
print(s, big[999], "héllo".utf8.count, String(decoding: Array("héllo".utf8), as: UTF8.self))
