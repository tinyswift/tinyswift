// `a? += b` changes what `a` holds, when it holds something.
struct P { var n = 1 }
final class Node { var n: Int; init(_ n: Int) { self.n = n } }
var counts = ["a": 1]
var number: Int? = 3
var p: P? = P()
p?.n += 2
counts["a"]? += 10
counts["zz"]? += 1
number? -= 1
print(counts, number ?? 0, p?.n ?? 0)
number? = 7
print(number ?? 0)
number = nil
number? = 8
print(number == nil)
var node: Node? = Node(1)
let first = node
node? = Node(2)
print(node?.n ?? 0, first?.n ?? 0)
var words: [String?] = ["a", nil]
words[0]? += "b"
words[1]? += "c"
print(words[0] ?? "-", words[1] ?? "-")
// A choice of numbers takes its type from the other side.
let area = 1.5
let big = area > 1
print(area > (big ? 1 : 2), (big ? 3 : 4) * area)
