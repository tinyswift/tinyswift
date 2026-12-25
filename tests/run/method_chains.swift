// Library methods on receivers that are calls themselves: chained
// sequence, set, dictionary and string methods.

let xs = [5, 3, 8, 1]
print(xs.filter { $0 > 2 }.sorted())
print(xs.map { $0 * 2 }.filter { $0 > 5 }.reduce(0, +))
let s: Set = [3, 1, 2]
let f = s.filter { $0 > 1 }
print(f.sorted())
let d = ["a": 1, "b": 2]
print(d.keys.sorted(), d.values.sorted())
print("a,b,c".split(separator: ",").map { String($0) }.joined(separator: "-"))
print(xs.sorted().first!, xs.enumerated().map { $0.offset + $0.element })
print(Array(xs.reversed()), xs.reversed().map { $0 })
print((1...5).map { $0 * $0 }.filter { $0 % 2 == 1 })
print(s.filter { $0 > 1 }.sorted())
print(Set([4, 4, 5]).sorted(), Set([1, 2]).union([3]).count)
let words = ["b", "a"]
print(words.map { $0.uppercased() }.joined(separator: "+"))
print("  hi  ".lowercased().dropFirst(2).count)
print(String(42).count, String(7).hasPrefix("7"))
print([3, 1].sorted().map { $0 * 2 }.reversed().map { String($0) })
print((1...4).filter { $0 % 2 == 0 }.map { $0 * 10 }.min()!)
print(["x": 2].mapValues { $0 + 1 }.keys.sorted())
print([1, 2, 3].map { Double($0) }.reduce(0, +).rounded())
print("a-b".split(separator: "-").count, "abc".reversed().map { String($0) }.joined())
let scores = ["ann": 3, "bob": 0]
print(scores.filter { $0.value > 0 }.keys.sorted(), scores.compactMapValues { $0 > 0 ? $0 * 2 : nil })
