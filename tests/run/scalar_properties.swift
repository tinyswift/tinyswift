// What Unicode says of characters, slices in extensions of collections, and
// the first and last of the indices of a collection.
for s in "aZ5 é½".unicodeScalars {
    let p = s.properties
    print(s, p.isAlphabetic, p.isUppercase, p.isLowercase, p.isWhitespace, p.numericType != nil, p.numericValue ?? -1)
}
let sharp: Unicode.Scalar = "ß"
print(sharp.properties.uppercaseMapping, sharp.properties.numericType == nil)
print("x1 y22".unicodeScalars.filter { $0.properties.numericType == .decimal }.count)
print("fa-9g".unicodeScalars.map { $0.properties.isASCIIHexDigit })

extension Collection {
    func rest(_ n: Int) -> SubSequence { self[...].dropFirst(n) }
    func second() -> Element? {
        let i = index(after: startIndex)
        return i == endIndex ? nil : self[i]
    }
}
let ages = ["ann": 30]
print([1, 2, 3].rest(1), "swift".rest(2), ages.rest(0).count, ages.second() == nil, [4, 5].second() ?? 0)

struct Ring: RandomAccessCollection {
    let items: [String]
    var startIndex: Int { 10 }
    var endIndex: Int { 10 + items.count }
    subscript(i: Int) -> String { items[i - 10] }
}
struct Steps: Collection {
    let count: Int
    var startIndex: Int { 0 }
    var endIndex: Int { count }
    func index(after i: Int) -> Int { i + 1 }
    subscript(i: Int) -> Int { i * i }
}
let ring = Ring(items: ["a", "b", "c"])
print(ring.indices.first!, ring.indices.last!, ring.rest(1).map { $0 })
let steps = Steps(count: 4)
print(steps.indices.first!, steps.indices.count, Steps(count: 0).indices.first == nil, Array(steps.rest(2)))
// Numbers from bytes in a given order.
print(UInt16(bigEndian: UInt16(1).bigEndian), UInt32(littleEndian: 7), Int64(bigEndian: 1))
