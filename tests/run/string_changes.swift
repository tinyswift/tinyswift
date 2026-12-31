// Changing parts of a string in place.
var s = "hello world"
s.removeAll { $0 == "o" }
print(s)
s.removeAll(where: { "l ".contains($0) })
print(s)
s = "héllo"
let first = s.startIndex
s.replaceSubrange(first..<s.index(first, offsetBy: 2), with: "Ja")
print(s)
s.replaceSubrange(s.index(before: s.endIndex)..<s.endIndex, with: "")
s.replaceSubrange(s.endIndex..<s.endIndex, with: "!?")
print(s)
s.removeSubrange(s.index(after: s.startIndex)..<s.index(s.startIndex, offsetBy: 3))
print(s, s.count)
s.removeSubrange(s.startIndex..<s.endIndex)
print(s.isEmpty)
s = "done"
let one: Set = [4]
print(one.randomElement() ?? 0, Set<Int>().randomElement() ?? 0)
