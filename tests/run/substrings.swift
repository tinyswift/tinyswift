// `Substring`: a part of a string with the string's indices.
let text = "key=value;k2=v2"
let rest = text[text.index(after: text.firstIndex(of: ";")!)...]
let equals = rest.firstIndex(of: "=")!
print(rest, text[..<equals], rest.startIndex == text.startIndex, rest.endIndex == text.endIndex)
print(type(of: rest), type(of: text.split(separator: ";")), type(of: String(rest)))

// Members of its own, and those of the string.
print(rest.count, rest.isEmpty, rest.first!, rest.last!, rest.dropFirst(), rest.dropLast(2), rest.prefix(2), rest.suffix(2))
print(rest.uppercased(), rest.hasPrefix("k2"), rest.hasSuffix(text), rest.contains("="), rest.contains("2="))
print(rest.map { String($0) }.joined(separator: "."), rest.filter { $0 != "2" }, String(rest.reversed()))
print(rest.utf8.count, rest.unicodeScalars.count, rest.enumerated().map { "\($0)\($1)" })
print(rest.prefix(while: { $0 != "=" }), rest.drop(while: { $0 != "=" }), rest.lastIndex(of: "2")! > equals)
for c in rest { print(c, terminator: " ") }
print()

// Parts of parts.
let line = "  let x = 10  // ten  "
let code = line[..<line.firstIndex(of: "/")!]
let words = code.split(separator: " ")
print(words, words.count, words[0] == "let", words.joined(separator: "_"))
print(Int(words[3])! + 1, Double("1.5".prefix(3))!, Int(code) as Any)
let middle = words[1]
print(line[..<middle.startIndex].count, line.distance(from: line.startIndex, to: middle.endIndex))
print(code[middle.startIndex...middle.startIndex], code[middle.startIndex..<code.endIndex].count)
print("a,b,,c".split(separator: ",", omittingEmptySubsequences: false), "a b c".split(separator: " ", maxSplits: 1))

// Changes are of a copy.
var part = text.prefix(3)
part.append("!")
part += "?"
part.append(contentsOf: rest)
print(part, text)
part.removeFirst()
part.removeLast(3)
part.insert("<", at: part.startIndex)
print(part, part.removeFirst(), part.popLast()!, part)
part.removeAll()
print(part.isEmpty, part == "")

// Comparisons, hashing, literals.
let literal: Substring = "k2=v2"
print(literal == rest, rest == "k2=v2", rest < "z", rest != literal, rest == String(literal), text == text[...])
var counts: [Substring: Int] = [:]
for w in "a b a c b a".split(separator: " ") { counts[w, default: 0] += 1 }
print(counts["a"]!, counts.count, Set("x y x".split(separator: " ")).count)
print("a b a c".split(separator: " ").sorted(), ["b", "a"].map { $0.prefix(1) }.max()!)
print("<" + rest + ">", String("ab".dropFirst()) + "c", "\(rest)")
switch rest.prefix(2) {
case "k1": print("one")
case "k2": print("two")
default: print("other")
}
func shout(_ s: Substring) -> String { s.uppercased() + "!" }
print(shout("abc"), shout("abc".dropLast()), Substring("xyz"), rest.description.count)
debugPrint(rest, [rest])

// Characters of several scalars.
let flags = "e\u{301}🇮🇳🇫🇷z"
print(flags.count, flags.dropFirst(), flags.dropFirst().first!, flags.dropLast().last!, flags.dropFirst().dropLast().count)
let i = flags.index(flags.startIndex, offsetBy: 2)
print(flags[i...], flags[i...].index(after: i) == flags.index(after: i), flags[i], flags[i...].indices.count)
