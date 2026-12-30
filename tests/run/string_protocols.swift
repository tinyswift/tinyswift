// `StringProtocol`: what `String` and `Substring` share.
func describe<S: StringProtocol>(_ s: S) -> String {
    let middle = s.index(s.startIndex, offsetBy: s.count / 2)
    return "\(s.count) \(s.uppercased()) \(s[middle]) \(s[middle...]) \(s.hasPrefix("ab"))"
}
let whole = "abcdef"
print(describe(whole), "|", describe(whole.dropFirst(3)))

extension StringProtocol {
    var words: [SubSequence] { split(separator: " ") }
    func count(of c: Character) -> Int { filter { $0 == c }.count }
}
print("one two".words, "a b a".dropFirst().words.count, "banana".count(of: "a"), "banana".suffix(3).count(of: "a"))

// As collections.
func firstTwo<C: Collection>(_ c: C) -> [C.Element] { Array(c.prefix(2)) }
func last<C: BidirectionalCollection>(_ c: C) -> C.Element? { c.last }
print(firstTwo(whole.suffix(4)), last(whole.dropLast())!, firstTwo("xyz"))
struct Reader<Text: StringProtocol> {
    var rest: Text.SubSequence
    init(_ text: Text) { rest = text[...] }
    mutating func word() -> Text.SubSequence? {
        rest = rest.drop(while: { $0 == " " })
        if rest.isEmpty { return nil }
        let end = rest.firstIndex(of: " ") ?? rest.endIndex
        defer { rest = rest[end...] }
        return rest[..<end]
    }
}
var reader = Reader("  let  x = 1".dropFirst())
while let w = reader.word() { print(w, terminator: ",") }
print()
var part = "hello world".dropFirst(6)
part.replaceSubrange(part.startIndex..<part.index(after: part.startIndex), with: "W")
part.insert(contentsOf: "my ", at: part.startIndex)
print(part, part.count, part.distance(from: part.startIndex, to: part.endIndex))
let same: Bool = whole.prefix(3).elementsEqual("abc") && whole.starts(with: whole.prefix(2))
print(same, whole.prefix(3).compactMap { $0.asciiValue }.reduce(0) { $0 + Int($1) })
