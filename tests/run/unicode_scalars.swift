// Unicode.Scalar: making scalars, their values and text, and the scalars of
// strings and characters.
let n = 97
let a = Unicode.Scalar(n)!
let b: UInt8 = 66
let fromByte = Unicode.Scalar(b)
let code: UInt32 = 0x1F600
let smile = Unicode.Scalar(code)!
let surrogate: UInt32 = 0xD800
print(a, fromByte, Character(smile), String(smile), a < fromByte, Unicode.Scalar(surrogate) == nil)
print(a.value, smile.value, a.isASCII, smile.isASCII)

let s = "añ😀"
print(s.unicodeScalars.count, s.unicodeScalars.map { $0.value })
let ch: Character = "é"
for u in ch.unicodeScalars {
    print(u.value, u.isASCII)
}
print(Character("x").unicodeScalars.first!.value)

let u: Unicode.Scalar = "a"
let w: UnicodeScalar = "ж"
var seen: [Unicode.Scalar: Int] = [:]
seen[u] = 1
seen[w] = 2
seen["a"] = 3
print(u, w, w.value, seen.count, u == "a", [u, w].max()!)

func hexScalar(_ hex: String) -> Character? {
    guard let v = Int(hex, radix: 16), let s = Unicode.Scalar(v) else {
        return nil
    }
    return Character(s)
}
let face: Character = hexScalar("1F600") ?? "?"
print(face, hexScalar("D800") == nil, hexScalar("zz") == nil)
