// Indices of strings whose characters take several bytes and scalars:
// going back must find the same characters as going forward.
let texts = [
    "", "a", "plain text", "naïve café", "e\u{301}e\u{301}x\u{301}\u{302}", "привет, мир", "日本語テキスト",
    "👩‍👩‍👧‍👦👍🏽 ok", "🇩🇪🇫🇷🇮🇳", "x🇩🇪🇫🇷", "🇩🇪🇫🇷🇮🇳a🇮🇳🇩🇪", "a\r\nb\n\r\n\n", "각각\u{1112}\u{1161}\u{11AB}",
    "a\u{200D}b👩\u{200D}🚀\u{200D}", "\u{301}start", "\u{600}1 \u{600}", "❤️‍🔥❤️", "ไทย नमस्ते",
]
for text in texts {
    var ahead: [Character] = []
    var i = text.startIndex
    while i < text.endIndex {
        ahead.append(text[i])
        i = text.index(after: i)
    }
    var back: [Character] = []
    while i > text.startIndex {
        i = text.index(before: i)
        back.append(text[i])
    }
    let same = ahead == Array(text) && Array(back.reversed()) == ahead && ahead.last == text.last
    let far = text.index(text.endIndex, offsetBy: -text.count)
    print(text.count, same, far == text.startIndex, text.distance(from: text.endIndex, to: far))
    print(String(text.dropLast()), String(text.suffix(2)), String(text.dropFirst(2)), String(text.prefix(1)))
}

var line = "дом🏠, café"
let comma = line.firstIndex(of: ",")!
print(line[..<comma], line[comma...], line[...comma], line.distance(from: line.startIndex, to: comma))
line.insert("!", at: comma)
line.insert(contentsOf: "👍🏽👍", at: line.startIndex)
print(line, line.count)
print(line.remove(at: line.index(before: line.endIndex)), line.removeFirst(), line)
let end = line.endIndex
print(line.index(end, offsetBy: -3, limitedBy: line.startIndex).map { line[$0] } ?? "-")
print(line.index(end, offsetBy: -30, limitedBy: line.startIndex) == nil)
print(line.index(line.startIndex, offsetBy: line.count, limitedBy: end)! == end)
print(line.lastIndex(of: "🏠").map { String(line[$0...]) } ?? "-", line.lastIndex(of: "z") == nil)
print(line.split(separator: "🏠"), line.split(separator: "a", maxSplits: 1), "ééé".split(separator: "é"))
print(line.prefix { $0 != "м" }, line.drop { $0 != "м" })

// Indic consonants joined by a virama are one character.
for word in ["नमस्ते", "क्षत्रिय", "विद्यार्थी", "বাংলাদেশ্ক", "ക്ഷമ", "తెలుగు క్షేత్రం", "क्\u{200D}ष", "क्\u{200C}ष", "क\u{93C}्त", "க்ஷ", "a्त"] {
    print(word.count, word.map { String($0) }, word.last!, String(word.reversed()).count)
}
var long = ""
for _ in 0..<2000 {
    long += "क्षत्रियनमस्ते한국어각👩‍👩‍👧é"
}
var steps = 0
var at = long.endIndex
while at > long.startIndex {
    at = long.index(before: at)
    steps += 1
}
print(steps, long.count)
