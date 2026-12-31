// `CharacterSet` with characters of one's own, and what is split at them.
import Foundation
print("a,b;c;;d".components(separatedBy: CharacterSet(charactersIn: ",;")))
print("one two\nthree".components(separatedBy: .whitespacesAndNewlines), "a--b".components(separatedBy: "--"))
print("(x)".trimmingCharacters(in: CharacterSet(charactersIn: "()")), "  y ".trimmingCharacters(in: .whitespaces))
var set = CharacterSet.letters.union(.decimalDigits)
set.insert(charactersIn: "_")
for u in "aZ9_-é ".unicodeScalars { print(set.contains(u), terminator: " ") }
print()
let odd = set.inverted
print(odd.contains("-"), odd.contains("a"), "a-b c".components(separatedBy: set.inverted))
print("a1b22".components(separatedBy: CharacterSet.decimalDigits).filter { !$0.isEmpty })
let vowels = CharacterSet(charactersIn: "aeiou")
print("education".unicodeScalars.filter { !vowels.contains($0) }.count)
print("education".unicodeScalars.filter { CharacterSet.letters.subtracting(vowels).contains($0) }.map { String($0) }.joined())
print("Hello World".components(separatedBy: .uppercaseLetters))
let digits = CharacterSet(charactersIn: "0"..."5")
print(digits.contains("3"), digits.contains("7"))
let letters: ClosedRange<Character> = "a"..."z"
let first: Character = "m"
print(letters.contains("q"), letters.contains("Q"), (first..."z").contains("b"), ("a"..."c").contains("bb"))
