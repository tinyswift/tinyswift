// Inserting in the middle in place, which copies of the string must not see.
var s = "0123456789é"
let before = s
let at = s.index(s.startIndex, offsetBy: 3)
s.insert("-", at: at)
let once = s
s.insert(contentsOf: "👍🏽ab", at: at)
s.insert(contentsOf: "", at: at)
s.insert(contentsOf: s, at: at)
print(before, once, s)
var literal = "ab"
literal.insert("x", at: literal.startIndex)
literal.insert("y", at: literal.endIndex)
print(literal)
var empty = ""
empty.insert(Character("\(literal.count)"), at: empty.startIndex)
print(empty)
struct Line { var text = "head tail" }
var line = Line()
let old = line
for i in 0..<20 {
    line.text.insert(Character("\(i % 10)"), at: line.text.index(line.text.startIndex, offsetBy: 5))
}
print(line.text, old.text)
var all = [line.text, "b"]
all[0].insert("*", at: all[0].index(after: all[0].startIndex))
print(all, line.text)
var long = "ab"
for _ in 0..<5_000 {
    long.insert("é", at: long.index(after: long.startIndex))
}
print(long.count, long.utf8.count, long.first!, long.last!)
