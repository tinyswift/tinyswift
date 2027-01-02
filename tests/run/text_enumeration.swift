// The words and lines of a text, and searches for characters of a set.
import Foundation

let text = "One two, three!\nIt isn't 3.5 yet"
var words: [String] = []
text.enumerateSubstrings(in: text.startIndex..., options: .byWords) { word, _, _, _ in
    words.append(word!)
}
print(words)
text.enumerateSubstrings(in: text.startIndex..<text.endIndex, options: .byLines) { line, range, _, _ in
    print(line ?? "-", text.distance(from: range.lowerBound, to: range.upperBound))
}
var last = ""
text.enumerateSubstrings(in: text.startIndex..., options: [.byWords, .reverse]) { word, _, _, stop in
    last = word!
    stop = true
}
print(last)
"añ👍".enumerateSubstrings(in: "añ👍".startIndex..., options: .byComposedCharacterSequences) { c, _, _, _ in
    print(c!)
}

let digits = CharacterSet.decimalDigits
if let r = text.rangeOfCharacter(from: digits) {
    print(text[r], text[..<r.lowerBound].count)
}
if let r = text.rangeOfCharacter(from: digits, options: .backwards) {
    print(text[r])
}
print("none".rangeOfCharacter(from: digits) == nil, "abc".rangeOfCharacter(from: .letters) != nil)
