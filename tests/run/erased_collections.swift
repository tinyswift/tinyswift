// `AnyCollection` and its like, the bytes of a string in place, and texts
// that would be translated.
import Foundation

let numbers = AnyCollection([1, 2, 3])
print(numbers.count, numbers.first!, numbers.map { $0 * 2 }, numbers[numbers.index(after: numbers.startIndex)])

let all: [AnyCollection<Int>] = [AnyCollection([7]), AnyCollection(Set([2])), AnyCollection(1...3)]
print(all.map { $0.count }, all.joined().reduce(0, +))

let row = AnyRandomAccessCollection(["a", "b", "c"])
print(row.reversed().joined(), row.last!, row.distance(from: row.startIndex, to: row.endIndex))
print(AnyBidirectionalCollection("xyz").last!)

func longest(_ all: [AnyCollection<Character>]) -> String {
    String(all.max { $0.count < $1.count } ?? AnyCollection(""))
}

print(longest([AnyCollection("ab"), AnyCollection(["c", "d", "e"]), AnyCollection("f")]))

var word = "héllo"
print(word.withUTF8 { $0.count }, word.withUTF8 { bytes in bytes.reduce(0) { $0 + Int($1) } })
print(NSLocalizedString("greeting", comment: "the first line"), NSLocalizedString("k", value: "Hi", comment: ""))
