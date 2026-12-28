// Members of the standard library's types that take or give collections.
let squares = Dictionary(uniqueKeysWithValues: (1...3).map { ($0, $0 * $0) })
print(squares[1]!, squares[2]!, squares[3]!, squares.count)
let ages = Dictionary(uniqueKeysWithValues: zip(["ann", "bob"], [31, 25]))
print(ages["ann"]!, ages["bob"]!)
let byParity = Dictionary(grouping: [1, 2, 3, 4, 5]) { $0 % 2 == 0 }
print(byParity[true]!, byParity[false]!)
let byFirst = Dictionary(grouping: ["apple", "avocado", "bean"], by: { $0.first! })
print(byFirst["a"]!, byFirst["b"]!)
let totals = Dictionary([("a", 1), ("b", 2), ("a", 3)], uniquingKeysWith: { $0 + $1 })
print(totals["a"]!, totals["b"]!)
var counts = ["x": 1, "y": 2]
counts.merge(["y": 10, "z": 3]) { old, new in old + new }
print(counts["x"]!, counts["y"]!, counts["z"]!)
let kept = counts.merging(["x": 100], uniquingKeysWith: { old, _ in old })
print(kept["x"]!, counts.count)
counts.reserveCapacity(10)
counts.removeAll(keepingCapacity: true)
print(counts.isEmpty, counts.first == nil)

var s = "swift"
s.insert("!", at: s.endIndex)
s.insert(contentsOf: "tiny", at: s.startIndex)
print(s)
print(s.remove(at: s.startIndex), s.removeLast(), s.removeFirst(), s)
s.removeLast(2)
s.removeFirst(1)
print(s, s.popLast()!, s, s.indices.count)
print("aab".prefix { $0 == "a" }, "aab".drop { $0 == "a" }, Array("é😀".utf16))
s.reserveCapacity(20)
s.removeAll()
print(s.isEmpty, s.popLast() == nil)

print((1..<10).prefix(2), (1..<10).dropFirst(3), (1..<10).suffix(2), (1..<10).dropLast())
print((1..<10).overlaps(3..<4), (1...3).overlaps(4...5), (1..<10).clamped(to: 5..<20))
print((1..<10).first!, (1..<10).last!, (1...10).last!, (5..<5).first == nil)

var seen: Set = [1, 2]
seen.reserveCapacity(10)
seen.formUnion(2...4)
print(seen.count, seen.union([9]).count, seen.intersection(1..<3).count, seen.subtracting([1]).contains(1))
print(seen.isSubset(of: [1, 2, 3, 4, 5]), seen.isSuperset(of: [1]))
seen.removeAll(keepingCapacity: true)
print(seen.popFirst() == nil)

for (a, b) in zip("abc", 1...5).prefix(2) {
    print(a, b)
}
for (i, c) in "hi".enumerated() {
    print(i, c)
}
print(zip([1, 2, 3], ["a", "b"]).map { "\($0)\($1)" })

var a = 1
var b = 2
swap(&a, &b)
print(a, b)
assert(a == 2)
assert(b == 1, "b is \(b)")

func total<S: Sequence>(_ xs: S) -> Int where S.Element == Int {
    var t = 0
    for x in xs {
        t += x
    }
    return t
}
print(total([1, 2]), total(1...3), total(Set([4])), total([1, 2, 3].dropFirst()))
func count<S: Sequence>(_ xs: S) -> Int {
    var n = 0
    for _ in xs {
        n += 1
    }
    return n
}
print(count("abc"), count(["a": 1]), count([[1]]))

// Inserting at the end, in the middle and at the start of a string.
var inserted = "bd"
let whole = inserted
inserted.insert("e", at: inserted.endIndex)
inserted.insert(contentsOf: "fg", at: inserted.endIndex)
inserted.insert("c", at: inserted.index(after: inserted.startIndex))
inserted.insert("a", at: inserted.startIndex)
print(inserted, whole)
