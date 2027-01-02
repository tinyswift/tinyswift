// The views of strings have the strings' indices.
let text = "key=välue;next=2"
let bytes = text.utf8
if let equals = bytes.firstIndex(of: UInt8(ascii: "=")), let end = bytes.firstIndex(of: UInt8(ascii: ";")) {
    print(text[..<equals], text[bytes.index(after: equals)..<end])
    print(bytes.distance(from: equals, to: end), text.distance(from: equals, to: end))
    print(String(bytes[..<equals]) ?? "none", Substring(bytes[equals...]))
}
print(bytes.count, text.count, text.utf16.count, text.unicodeScalars.count)
var i = text.utf8.startIndex
var digits: [UInt8] = []
while i != text.utf8.endIndex {
    let b = text.utf8[i]
    if b >= UInt8(ascii: "0") && b <= UInt8(ascii: "9") {
        digits.append(b)
    }
    text.utf8.formIndex(after: &i)
}
print(digits)
// A part that ends inside a character.
let inside = bytes.index(bytes.startIndex, offsetBy: 6)
print(String(bytes[..<inside]) == nil, bytes[inside] == 0xA4)
print(Array(bytes.prefix(3)), Array(bytes.suffix(2)), Array(bytes.dropFirst(14).reversed()))
print(bytes.index(bytes.startIndex, offsetBy: 99, limitedBy: bytes.endIndex) == nil)
// Scalars.
var flags = "e\u{301}🇮🇳"
let scalars = flags.unicodeScalars
print(flags.count, scalars.count, scalars[scalars.startIndex], scalars.last!.value)
for k in scalars.indices {
    print(scalars[k].value, terminator: " ")
}
print()
if let accent = scalars.firstIndex(where: { $0.value == 0x301 }) {
    print(scalars[..<accent].count, String(scalars[scalars.index(after: accent)...]))
}
flags.unicodeScalars.append("!")
print(flags, flags.count)
var view = String.UnicodeScalarView()
view.append(contentsOf: "abc".unicodeScalars)
view.insert("-", at: view.index(after: view.startIndex))
view.remove(at: view.startIndex)
print(String(view), view.contains("c"), view.reversed().map { String($0) })
// UTF-16 units.
let units = "a😀b".utf16
var at = units.startIndex
while at < units.endIndex {
    print(units[at], terminator: " ")
    at = units.index(after: at)
}
print(units[units.index(before: units.endIndex)], units[units.index(units.startIndex, offsetBy: 2)])
// A parser that walks over the bytes.
struct Reader {
    let source: String
    var position: String.Index
    init(_ source: String) {
        self.source = source
        position = source.startIndex
    }
    mutating func number() -> Int? {
        let utf8 = source.utf8
        while position < utf8.endIndex, utf8[position] == UInt8(ascii: " ") {
            position = utf8.index(after: position)
        }
        let start = position
        while position < utf8.endIndex, (UInt8(ascii: "0")...UInt8(ascii: "9")).contains(utf8[position]) {
            position = utf8.index(after: position)
        }
        return Int(source[start..<position])
    }
}
var reader = Reader("12 7  305")
while let n = reader.number() {
    print(n, terminator: " ")
}
print()
// The types have names, and what takes sequences takes them.
func checksum(_ bytes: String.UTF8View) -> Int {
    return bytes.reduce(0) { ($0 &* 31 &+ Int($1)) % 65521 }
}
func total<S: Sequence>(_ bytes: S) -> Int where S.Element == UInt8 {
    return bytes.reduce(0) { $0 + Int($1) }
}
func first<C: Collection>(_ c: C) -> C.Element? {
    return c.isEmpty ? nil : c[c.startIndex]
}
print(checksum(text.utf8), total(text.utf8), total("ab".utf8.dropLast()), first("xyz".utf8)!, first("xyz".utf16)!)
let word = "  trimmed "[...]
let part = word.utf8.drop { $0 == 32 }
print(Substring(part), word.utf8.count, "\(text.utf8[text.utf8.startIndex])")
print(Character("é").utf8.count, Array(Character("é").utf8), Character("é").unicodeScalars.first!)
struct Split {
    var rest: Substring.UTF8View
    mutating func next() -> Substring? {
        guard let comma = rest.firstIndex(of: UInt8(ascii: ",")) else {
            return nil
        }
        let piece = rest[..<comma]
        rest = rest[rest.index(after: comma)...]
        return Substring(piece)
    }
}
var split = Split(rest: "one,two,three"[...].utf8)
while let piece = split.next() {
    print(piece)
}
print(Substring(split.rest))
