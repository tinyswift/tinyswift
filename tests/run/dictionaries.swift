// Dictionaries: hashing, copy-on-write, default subscripts, iteration.
// Iteration order is unspecified in Swift, so output never depends on it.

var ages = ["Ada": 36]
print(ages, ages.count, ages["Ada"] ?? 0, ages["Bob"] ?? -1)
ages["Bob"] = 7
ages["Ada"] = nil
print(ages, ages.isEmpty)
var counts: [String: Int] = [:]
for w in ["a", "b", "a", "c", "a"] {
    counts[w, default: 0] += 1
}
print(counts["a"] ?? 0, counts["b"] ?? 0, counts.count)
let keys = counts.keys.sorted()
print(keys)
var total = 0
for (k, v) in counts {
    total += v
    if k == "zz" { break }
}
print(total)
var groups = [Int: [String]]()
groups[1, default: []].append("x")
groups[1, default: []].append("y")
groups[2, default: []].append("z")
print(groups[1] ?? [], groups[2] ?? [], groups[3] ?? [])
var copy = counts
copy["a"] = 100
print(counts["a"] ?? 0, copy["a"] ?? 0, copy == counts, counts == ["a": 3, "b": 1, "c": 1])
print(copy.removeValue(forKey: "a") ?? -1, copy.removeValue(forKey: "a") ?? -1, copy.count)
print(copy.updateValue(9, forKey: "b") ?? -1, copy["b"] ?? 0)
copy.removeAll()
print(copy, copy.count)
var big: [Int: Int] = [:]
for i in 0..<1000 { big[i] = i * i }
for i in 0..<1000 where i % 3 == 0 { big[i] = nil }
var s = 0
for (_, v) in big { s += v }
print(big.count, big[999] ?? -1, big[998] ?? -1, s)
let flags: [Bool: String] = [true: "yes"]
print(flags[true] ?? "", flags.values.sorted(), flags.keys.count)

enum Color {
    case red, green, blue
}
struct Score {
    var points: Int
    var history: [Int] = []
}
var scores: [Color: Score] = [.red: Score(points: 1)]
scores[.green, default: Score(points: 0)].points += 5
scores[.green, default: Score(points: 0)].history.append(5)
print(scores[.red] ?? Score(points: -1), scores[.green]?.history ?? [], scores[.blue] == nil)
var byLength: [Int: [String]] = [:]
for word in ["swift", "go", "rust", "c", "zig", "odin"] {
    byLength[word.count, default: []].append(word)
}
for n in byLength.keys.sorted() {
    print(n, byLength[n] ?? [])
}
let emptyCopy = [String: Int]()
print(emptyCopy == [:], emptyCopy.isEmpty, ["k": [1, 2]] == ["k": [1, 2]])
