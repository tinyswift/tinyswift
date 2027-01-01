// Conditions of loops that read `last` and `first`, which change in the loop.
func trimmed(_ s: String, _ c: Character) -> String {
    var out = s
    while out.last == c { out.removeLast() }
    while out.first == c { out.removeFirst() }
    return out
}
print(trimmed("00100", "0"), trimmed("0000", "0").isEmpty)
var stack = [3, 1, 1, 1]
while stack.last == 1 { stack.removeLast() }
while stack.first != nil { print(stack.removeFirst()) }
var words = ["b", "a", "a"]
while words.last == "a" && words.count > 0 { words.removeLast() }
print(words)
func take(_ s: inout String) -> Bool { s.removeLast(); return true }
var t = "abc"
print(take(&t) && t.last == "b", take(&t) && t.last == "b")
var left: Substring = "  x"
while left.first == " " { left = left.dropFirst() }
print(left)
repeat { stack.append(stack.count) } while stack.last != 2
print(stack)
var seen: [Int] = [5, 6, 7]
while seen.max() != seen.first { seen.removeLast() }
print(seen, seen.last == 5 ? "five" : "other")
