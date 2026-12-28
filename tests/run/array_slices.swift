// Slices of arrays: they keep the array's indices and share its elements.
let xs = [10, 20, 30, 40, 50]
let middle = xs[1..<4]
print(middle, middle.count, middle.startIndex, middle.endIndex)
print(middle[1], middle[3], middle.first!, middle.last!)
for i in middle.indices {
    print(i, middle[i])
}
for x in middle {
    print(x)
}
for (i, x) in middle.enumerated() {
    print(i, x)
}
print(xs[2...], xs[...1], xs[..<2], xs[1...2], xs[2..<2].isEmpty)
print(middle[2...], middle[...2], middle[1..<2])
print(Array(middle), Array(middle)[0])
print(middle.map { $0 / 10 }, middle.reduce(0, +), middle.max()!, middle.contains(30))
print(middle == [20, 30, 40], middle == xs[1..<4], middle != xs[0..<3])

// Changing a slice leaves the array alone, and the other way around.
var part = xs[1..<3]
part[1] = 21
part.append(99)
part.append(contentsOf: [1, 2])
print(part, xs)
var ys = xs
let before = ys[0..<2]
ys[0] = 11
ys.removeLast()
print(before, ys)

// A queue that takes from the front.
var queue = ys[...]
while let x = queue.popFirst() {
    print(x, queue.count)
}
print(queue.popFirst() == nil, queue.popLast() == nil)

print(xs.prefix(2), xs.suffix(2), xs.dropFirst(), xs.dropFirst(4), xs.dropLast(3))
print(xs.prefix(9), xs.suffix(9), xs.dropFirst(9), xs.dropLast(9), xs.prefix(0))
print(xs.prefix(upTo: 1), xs.prefix(through: 1), xs.suffix(from: 3))
print(xs.prefix { $0 < 30 }, xs.drop { $0 < 30 })
print(xs.dropFirst().dropLast().prefix(2), xs.dropFirst(2).startIndex)

let words = ["a", "", "b", "c"].split(separator: "")
print(words, words.count)
print([1, 0, 2, 0, 0, 3].split(separator: 0))
print([1, 0, 2, 0, 0, 3].split(separator: 0, maxSplits: 1))
print([1, 0, 2, 0, 0, 3].split(separator: 0, omittingEmptySubsequences: false))
print([1, 2, 3, 4, 5].split { $0 % 2 == 0 })

func sum(_ xs: ArraySlice<Int>) -> Int {
    guard let x = xs.first else {
        return 0
    }
    return x + sum(xs.dropFirst())
}
print(sum(xs[...]), sum([1, 2, 3]))
let letters = Array("tinyswift")
print(String(letters[4...]), String(letters.dropFirst(4).prefix(2)), String(letters[..<4]))
print(["a", "b", "c"].dropFirst().joined(separator: "-"), xs[1..<3].map { $0 + 1 }, xs[3...].min()!)

// The array is worked out once, whatever bounds are left out.
func made() -> [Int] {
    print("made")
    return [1, 2, 3]
}
print(made()[...], made()[..<2][...0], made()[1...][...], made()[1...][..<2])
var table = [[1, 2, 3], [4, 5, 6]]
func row() -> Int {
    print("row")
    return 1
}
table[row()][1...] = [7]
table[row()][...0] = [8, 9]
table[row() - 1][...] = []
let word = "slice"
print(table, word[...])
