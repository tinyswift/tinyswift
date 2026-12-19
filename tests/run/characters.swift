let word = "héllo"
print(word.count)
for c in word {
    print(c, terminator: "|")
}
print()
let flags = "🇯🇵🇺🇸"
print(flags.count, "👨‍👩‍👧".count, "e\u{301}".count, "한국어".count)
let c: Character = "x"
print(c, c == "x", c < "y")
var chars = Array("abc")
chars.append("d")
print(chars, String(chars))
print(String(word.reversed()))
let firstCh: Character = word.first ?? "?"
let lastCh: Character = word.last ?? "?"
print(firstCh, lastCh, "".first == nil)
print(word.contains("ll"), word.contains("z"))
let csv = "a,b,,c"
print(csv.split(separator: ","))
var s = "ab"
s.append("c")
s.append(c)
print(s)
let mixed: [Character] = ["A", "b", "3", " ", "!", "é", "Ω"]
for m in mixed {
    print(m, m.isLetter, m.isNumber, m.isUppercase, m.isLowercase, m.isWhitespace, m.isPunctuation, m.isASCII)
}
print(Character("7").wholeNumberValue ?? -1)
let a: Character = "A"
print(a.asciiValue ?? 0, a.lowercased())
print(Int("42") ?? -1, Int("-17") ?? 0, Int("x1") ?? 0, Int8("300") ?? 0, Double("2.5") ?? 0, UInt8("255") ?? 0)
var counts: [Character: Int] = [:]
for ch in "banana" {
    counts[ch, default: 0] += 1
}
print(counts["a"] ?? 0, counts["n"] ?? 0)
let vowels = String(Array(word).filter { "aeiou".contains($0) })
print(vowels)
