// Parts of an array sorted and reversed in place, failable initializers as
// values, and key paths whose root the result says.
var xs = [5, 3, 9, 1, 7]
xs[1...].sort()
print(xs)
xs[..<3].reverse()
print(xs)
xs[1...3].sort { $0 > $1 }
print(xs)
xs[...].reverse()
print(xs)
xs[2..<4].sort(by: <)
print(xs)
xs[3...].shuffle()
print(xs.count, xs[..<3])

func nextPermutation(_ a: inout [Int]) -> Bool {
    guard let i = a.indices.dropLast().last(where: { a[$0] < a[$0 + 1] }) else { return false }
    let j = a.lastIndex { $0 > a[i] }!
    a.swapAt(i, j)
    a[(i + 1)...].reverse()
    return true
}
var p = [1, 2, 3]
var all = ["\(p)"]
while nextPermutation(&p) {
    all.append("\(p)")
}
print(all.joined(separator: " "))

var part = xs[1...2]
part.sort()
part.reverse()
print(part.count, part.startIndex)

struct Entry {
    let name: String
    let value: Int

    init?(line: Substring) {
        let parts = line.split(separator: "=")
        guard parts.count == 2, let value = Int(parts[1]) else { return nil }
        name = String(parts[0])
        self.value = value
    }
}
let entries = "a=1,b,c=3".split(separator: ",").compactMap(Entry.init(line:))
print(entries.map(\.name), entries.map(\.value))
let make = Entry.init(line:)
print(make("z=26")?.value ?? 0, make("z") == nil)

func ascending<T, Value: Comparable>(_ path: KeyPath<T, Value>) -> (T, T) -> Bool {
    { $0[keyPath: path] < $1[keyPath: path] }
}
print(entries.sorted(by: ascending(\.value)).map(\.name), entries.max(by: ascending(\.name))?.name ?? "")
print("a1b2".last(where: { $0.isLetter }) ?? "-")
print((1..<9).last(where: { $0 % 4 == 0 }) ?? 0)
print([1, 2, 3][0...].last { $0 < 3 } ?? 0)
print("abcab".dropFirst().last { $0 == "a" } ?? "-")
print(Bool("true")!, Bool("x") == nil, Bool("false") ?? true, ["true", "1"].compactMap(Bool.init), Bool(true))

// The raw type may be written as the protocol names it.
enum Grade: Int {
    typealias RawValue = Int
    case low = 1
    case high = 9
}
print(Grade(rawValue: 9) == .high, Grade.low.rawValue)
