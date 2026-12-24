// Common String methods: dropFirst/dropLast/prefix/suffix (Substrings in
// Swift, which print the same), starts(with:), replacing(_:with:), and
// Foundation's trimmingCharacters, replacingOccurrences, components.

import Foundation

let s = "  Hello, World  "
let t = s.trimmingCharacters(in: .whitespaces)
print("[\(t)]")
print(t.dropFirst(), t.dropFirst(7), t.dropLast(), t.dropLast(7))
print(t.prefix(5), t.suffix(5), t.prefix(100))
print(t.starts(with: "Hell"), t.starts(with: "World"))
print(t.replacing("o", with: "0"))
print(t.replacingOccurrences(of: "World", with: "There"))
print("a,b,,c".components(separatedBy: ","))
print("a--b--c".components(separatedBy: "--").count)
print("\n x \n".trimmingCharacters(in: .whitespacesAndNewlines))
print("123abc".trimmingCharacters(in: .decimalDigits))
let csv = "name;age"
for part in csv.components(separatedBy: ";") {
    print(part.uppercased())
}
print(String(t.dropFirst(7).prefix(3)))
