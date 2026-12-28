// Text functions look at 8 bytes at a time: every length, every place in a
// word, and characters of several bytes or scalars right next to separators.
func pieces(_ s: String, _ separator: Character) -> [String] {
    var out: [String] = []
    var piece = ""
    for c in s {
        if c == separator {
            if !piece.isEmpty { out.append(piece) }
            piece = ""
        } else {
            piece.append(c)
        }
    }
    if !piece.isEmpty { out.append(piece) }
    return out
}

let parts = [" ", "a", "bc", "  ", "defghij", "é", " \u{301}", "e\u{301}", "\r\n", "\n", "\r", "👩‍👩‍👧", "🇮🇳", "klmnopqrstu", "\u{600}", "x "]
let separators: [Character] = [" ", "a", "\n", "\r\n", "\r", "é", "u", "🇮🇳"]
var seed = 1
var wrong = 0
var total = 0
for _ in 0..<600 {
    var s = ""
    seed = (seed &* 1_103_515_245 &+ 12345) & 0x7fff_ffff
    for _ in 0..<(seed / 65536 % 12) {
        seed = (seed &* 1_103_515_245 &+ 12345) & 0x7fff_ffff
        s += parts[seed / 65536 % parts.count]
    }
    for separator in separators {
        let found = s.split(separator: separator)
        let want = pieces(s, separator)
        total += want.count
        if found.count != want.count {
            wrong += 1
            continue
        }
        for i in 0..<want.count {
            if String(found[i]) != want[i] { wrong += 1 }
        }
    }
}
print("split", total > 5000, wrong)

let letters = "abcdefghijklmnopqrstuvwxyz"
var a = ""
var seen: [String: Int] = [:]
for c in letters {
    let shorter = a
    a.append(c)
    if !(shorter < a) || a < shorter || shorter == a { print("prefix", a) }
    for other in ["!", "~", "é"] {
        let b = shorter + other
        if (b < a) != (other == "!") || b == a { print("last", b) }
        let long = b + "rest of the text"
        if (long < a + "rest of the text") != (other == "!") { print("middle", long) }
        seen[b] = b.count
        seen[long] = long.count
    }
}
var counted = 0
for (k, n) in seen {
    if k.count == n && seen[k + ""] == n { counted += 1 }
}
print("keys", seen.count, counted, seen["abcdefg"] == nil)
seen = [:]

for text in [
    "9223372036854775807", "9223372036854775808", "-9223372036854775808", "-9223372036854775809", "999999999999999999",
    "-999999999999999999", "1000000000000000000", "0000000000000000000000000012", "+7", "-", "", "12a", "99999999999999999999",
] {
    if let n = Int(text) { print(text, n) } else { print(text, "nil") }
}
for text in ["18446744073709551615", "18446744073709551616", "9999999999999999999", "99999999999999999999", "00000000000000000000001"] {
    if let n = UInt64(text) { print(text, n) } else { print(text, "nil") }
}

let copy = String(a)
a += "!"
print(copy.count, a.count, String(copy.reversed()).count)
print(String(decoding: Array("héllo wörld".utf8), as: UTF8.self), Array("".utf8).count, Array("né".utf8))
