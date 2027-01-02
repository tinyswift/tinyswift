// Programs with members of their own called `utf8`, and indices that need
// not be those of a character.
struct Cursor {
    private let utf8: String.UTF8View
    private var index: String.UTF8View.Index
    init(_ s: String) {
        utf8 = s.utf8
        index = utf8.startIndex
    }
    mutating func word() -> String? {
        while index < utf8.endIndex, utf8[index] == UInt8(ascii: " ") {
            utf8.formIndex(after: &index)
        }
        let start = index
        while index < utf8.endIndex, utf8[index] != UInt8(ascii: " ") {
            utf8.formIndex(after: &index)
        }
        return start == index ? nil : String(utf8[start..<index])
    }
}
var cursor = Cursor("né  deux ")
while let w = cursor.word() {
    print(w)
}
enum Form {
    case utf8, utf16
}
struct Encoded {
    let form: Form
    let utf8: [UInt8]
}
let encoded = Encoded(form: .utf8, utf8: Array("hé".utf8))
let all = encoded.utf8
print(encoded.form, all[1], "\(encoded.utf8[0])")
let cafe = "cafe\u{301}s"
let accent = cafe.unicodeScalars.firstIndex(where: { $0.value == 0x301 })!
print(accent.samePosition(in: cafe) == nil, String.Index(accent, within: cafe) == nil)
print(accent.samePosition(in: cafe.utf8) == accent, cafe.unicodeScalars[accent].value)
let s = cafe.unicodeScalars.index(after: accent)
print(s.samePosition(in: cafe).map { cafe[$0] } ?? "-", cafe.utf16.distance(from: cafe.startIndex, to: s))
let smile = "hi 😲"
let middle = smile.utf8.index(smile.utf8.startIndex, offsetBy: 5)
print(smile[smile.index(before: middle)] == " ", cafe[cafe.index(before: accent)])
var part = "abcdef".dropFirst(2)
part.replaceSubrange(part.startIndex...part.startIndex, with: "CC")
print(part, part.utf8.count)
