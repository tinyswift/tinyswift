// Text without accents, searches with patterns, and sets of characters.
import Foundation

func show(_ x: Any) { print(x) }
let cafe = "Café Crème"
show(cafe.folding(options: .diacriticInsensitive, locale: nil))
show(cafe.folding(options: [.diacriticInsensitive, .caseInsensitive], locale: nil))
show("ｆｕｌｌ".folding(options: .widthInsensitive, locale: nil))
show("é".decomposedStringWithCanonicalMapping.unicodeScalars.count)
show("e\u{301}".precomposedStringWithCanonicalMapping.unicodeScalars.count)
show("한글".decomposedStringWithCanonicalMapping.unicodeScalars.count)
if let r = cafe.range(of: "creme", options: [.caseInsensitive, .diacriticInsensitive]) {
    show(String(cafe[r]))
}
show("resume".compare("résumé", options: .diacriticInsensitive) == .orderedSame)
show(cafe.localizedStandardContains("CAFE"))

// Patterns.
let line = "order 66 and order 1234"
if let r = line.range(of: "[0-9]{3,}", options: .regularExpression) {
    show(String(line[r]))
}
show(line.range(of: "^and", options: .regularExpression) == nil)
show(line.replacingOccurrences(of: "([a-z]+) ([0-9]+)", with: "$2 $1", options: .regularExpression))
show(line.replacingOccurrences(of: "ORDER", with: "x", options: [.regularExpression, .caseInsensitive]))
show("  many   spaces ".replacingOccurrences(of: "\\s+", with: " ", options: .regularExpression))

// Sets of characters.
show("a,b;c".components(separatedBy: [",", ";"]))
show("--x--".trimmingCharacters(in: ["-"]))
var set = CharacterSet.letters
set.insert("_")
set.insert(charactersIn: "$")
show("_a$1".unicodeScalars.filter { set.contains($0) }.count)
set.remove("a")
set.invert()
show(set.contains("a"))
show("élan".localizedUppercase + "ABC".localizedLowercase + "two words".localizedCapitalized)
show("file9".localizedStandardCompare("file10") == .orderedAscending)
