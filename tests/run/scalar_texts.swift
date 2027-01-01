// Texts from views of Unicode scalars.
let s = "a-b c 1é"
print(String(s.unicodeScalars))
print(String(s.unicodeScalars.filter { $0 != "-" && $0.isASCII }))
var view = String.UnicodeScalarView()
view.append("x")
view.append(contentsOf: "yz".unicodeScalars)
print(String(view), view.count)
func digits(_ v: String.UnicodeScalarView) -> String {
    return String(v.filter { ("0"..."9").contains($0) })
}
print(digits("a1b22".unicodeScalars), "<\(digits("none".unicodeScalars))>")
print(String(String.UnicodeScalarView("héy".unicodeScalars.reversed())))
// Ranges of texts are ranges of what is looked for.
for u in "a5".unicodeScalars {
    print(("0"..."9").contains(u), "0"..<"6" ~= u)
}
for c in "a5" {
    print(("0"..."9").contains(c), "0"..<"6" ~= c)
}
print("a1b2".unicodeScalars.filter { ("0"..."9").contains($0) }.count)
print(("a"..."f").contains("cab"))
