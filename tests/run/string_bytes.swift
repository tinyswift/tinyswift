let s = "héllo, wörld"
let bytes = Array(s.utf8)
print(s.utf8.count, bytes.count, bytes[1], bytes[2])
var n = 0
for b in s.utf8 where b >= 128 {
    n += 1
}
print(n)
print(String(decoding: bytes, as: UTF8.self))
let part: [UInt8] = [104, 105, 0xC3, 0xA9]
print(String(decoding: part, as: UTF8.self))
let bad: [UInt8] = [65, 0xFF, 66, 0xE2, 0x82, 67, 0xF0, 0x9F, 0x98]
let fixed = String(decoding: bad, as: UTF8.self)
print(fixed, fixed.count, fixed.utf8.count)
print(Int("ff", radix: 16) ?? -1, Int("-101", radix: 2) ?? -1, Int("z", radix: 36) ?? -1)
print(Int("12a", radix: 10) ?? -1, Int("", radix: 10) ?? -1, Int("-", radix: 10) ?? -1)
print(Int("7fffffffffffffff", radix: 16) ?? -1, Int("8000000000000000", radix: 16) ?? -1)
print(Int("-8000000000000000", radix: 16) ?? -1, Int("+Z", radix: 36) ?? -1)
