// Characters (grapheme clusters) and string methods through tinyIR.
let word = "héllo"
print(word.count, "".count, word.isEmpty)
for c in word {
    print(c, terminator: "|")
}
print()
let flags = "🇯🇵🇺🇸"
print(flags.count, "👨‍👩‍👧".count, "e\u{301}".count, "한국어".count, "a\r\nb".count, "👍🏽!".count)
for f in flags {
    print(f, terminator: " ")
}
print()
let c: Character = "x"
let y: Character = "y"
print(c, c == "x", c < y, y < c, [c, y])
let firstCh: Character = word.first ?? "?"
let lastCh: Character = word.last ?? "?"
let lastFlag: Character = flags.last ?? "?"
print(firstCh, lastCh, "".first == nil, lastFlag)
var chars = Array("abc")
chars.append("d")
print(chars, String(chars), chars.count)
print(String(word.reversed()), String(flags.reversed()))
print(word.contains("ll"), word.contains("z"), word.contains(""))
print(word.hasPrefix("hé"), word.hasPrefix("l"), word.hasSuffix("lo"), word.hasSuffix(""))
print("Hello, World".uppercased(), "Hello, World".lowercased())
let csv = "a,b,,c,"
print(csv.split(separator: ","), "".split(separator: ","), "no commas".split(separator: ","))
var s = "ab"
s.append("c")
s.append(c)
s.append("?")
print(s)
print(String(repeating: "ab", count: 3), String(repeating: "x", count: 0).isEmpty)
var vowels = 0
for ch in "banana split" where ch == "a" || ch == "i" {
    vowels += 1
}
print(vowels)
let sorted = Array("swift").sorted()
print(sorted, String(sorted))
enum Planet: String {
    case mercury, venus = "Venus", earth
}
print(Planet(rawValue: "Venus") ?? .earth, Planet(rawValue: "venus") == nil, Planet.earth.rawValue)
