// Foundation's `NSRange` and `NSString`: text whose positions are counted in
// units of UTF-16.
var NSNotFound: Int { return Int.max }
struct NSRange: Hashable, CustomStringConvertible, Sendable {
    var location: Int
    var length: Int
    init() {
        location = 0
        length = 0
    }
    init(location: Int, length: Int) {
        self.location = location
        self.length = length
    }
    init(_ r: Range<Int>) {
        location = r.lowerBound
        length = r.count
    }
    init(_ r: ClosedRange<Int>) {
        location = r.lowerBound
        length = r.count
    }
    init(_ r: Range<String.Index>, in text: String) {
        location = r.lowerBound.utf16Offset(in: text)
        length = text[r].utf16.count
    }
    init(_ r: PartialRangeFrom<String.Index>, in text: String) {
        self.init(r.lowerBound..<text.endIndex, in: text)
    }
    var lowerBound: Int { return location }
    var upperBound: Int { return location + length }
    func contains(_ i: Int) -> Bool { return i >= location && i < location + length }
    func intersection(_ other: NSRange) -> NSRange? {
        let from = max(location, other.location)
        let to = min(upperBound, other.upperBound)
        return from < to || (from == to && (contains(from) || other.contains(from))) ? NSRange(location: from, length: to - from) : nil
    }
    func union(_ other: NSRange) -> NSRange {
        let from = min(location, other.location)
        return NSRange(location: from, length: max(upperBound, other.upperBound) - from)
    }
    var description: String { return "{\(location), \(length)}" }
}
func NSMakeRange(_ location: Int, _ length: Int) -> NSRange { return NSRange(location: location, length: length) }
func NSMaxRange(_ r: NSRange) -> Int { return r.location + r.length }
// The part of `text` that `r` counts in units of UTF-16.
func __tsRangeIn(_ text: String, _ r: NSRange) -> Range<String.Index>? {
    let count = text.utf16.count
    guard r.location >= 0, r.length >= 0, r.location <= count, r.length <= count - r.location else { return nil }
    return String.Index(utf16Offset: r.location, in: text)..<String.Index(utf16Offset: r.location + r.length, in: text)
}
extension Range where Bound == String.Index {
    init?(_ r: NSRange, in text: String) {
        guard let found = __tsRangeIn(text, r) else { return nil }
        self = found
    }
}
struct NSString: Hashable, CustomStringConvertible, ExpressibleByStringLiteral, Sendable {
    let __text: String
    init(string: String) { __text = string }
    init(stringLiteral value: String) { __text = value }
    var description: String { return __text }
    var length: Int { return __text.utf16.count }
    var __url: [Substring] { return __text.split(separator: "/") }
    var lastPathComponent: String {
        let parts = __url
        return parts.isEmpty ? (__text.isEmpty ? "" : "/") : String(parts[parts.count - 1])
    }
    var pathComponents: [String] {
        return (__text.hasPrefix("/") ? ["/"] : []) + __url.map { String($0) }
    }
    // Where the name's last dot is, if what follows is an extension.
    var __dot: Int? {
        let name = Array(lastPathComponent)
        guard let k = name.lastIndex(of: "."), k > 0, k < name.count - 1 else { return nil }
        return name.count - k
    }
    var pathExtension: String {
        guard let n = __dot else { return "" }
        return String(lastPathComponent.suffix(n - 1))
    }
    var __trimmed: String {
        var s = __text
        while s.count > 1 && s.hasSuffix("/") { s.removeLast() }
        return s
    }
    var deletingPathExtension: String {
        guard let n = __dot else { return __trimmed }
        return String(__trimmed.dropLast(n))
    }
    var deletingLastPathComponent: String {
        let s = __trimmed
        guard let k = s.lastIndex(of: "/") else { return "" }
        return k == s.startIndex ? "/" : String(s[..<k])
    }
    func appendingPathComponent(_ c: String) -> String {
        if __text.isEmpty { return c }
        var c = c
        while c.hasPrefix("/") { c.removeFirst() }
        let s = __trimmed
        return s.hasSuffix("/") ? s + c : s + "/" + c
    }
    func appendingPathExtension(_ e: String) -> String? { return __trimmed + "." + e }
    var isAbsolutePath: Bool { return __text.hasPrefix("/") || __text.hasPrefix("~") }
    func substring(with r: NSRange) -> String {
        guard let found = __tsRangeIn(__text, r) else { fatalError("Range or index out of bounds") }
        return String(__text[found])
    }
    func substring(from i: Int) -> String { return substring(with: NSRange(location: i, length: length - i)) }
    func substring(to i: Int) -> String { return substring(with: NSRange(location: 0, length: i)) }
    func range(of other: String) -> NSRange {
        guard let found = __text.range(of: other) else { return NSRange(location: NSNotFound, length: 0) }
        return NSRange(found, in: __text)
    }
    func replacingCharacters(in r: NSRange, with other: String) -> String {
        return substring(to: r.location) + other + substring(from: r.upperBound)
    }
    func appending(_ other: String) -> String { return __text + other }
    func hasPrefix(_ other: String) -> Bool { return __text.hasPrefix(other) }
    func hasSuffix(_ other: String) -> Bool { return __text.hasSuffix(other) }
    func contains(_ other: String) -> Bool { return __text.contains(other) }
    func components(separatedBy other: String) -> [String] { return __text.components(separatedBy: other) }
    func isEqual(to other: String) -> Bool { return __text == other }
    var uppercased: String { return __text.uppercased() }
    var lowercased: String { return __text.lowercased() }
    var integerValue: Int { return Int(__start { $0.isNumber }) ?? 0 }
    var doubleValue: Double { return Double(__start { $0.isNumber || $0 == "." }) ?? 0 }
    var boolValue: Bool {
        guard let c = __text.first(where: { !" +-0".contains($0) }) else { return false }
        return "YyTt123456789".contains(c)
    }
    func __start(_ fits: (Character) -> Bool) -> String {
        let s = __text.drop { $0.isWhitespace }
        let sign = s.hasPrefix("-") || s.hasPrefix("+") ? 1 : 0
        return String(s.prefix(sign)) + String(s.dropFirst(sign).prefix(while: fits))
    }
}
// `s as NSString` and `s as String`.
func __tsNSString(_ s: String) -> NSString { return NSString(string: s) }
func __tsFormatArg(_ value: NSString) -> __FormatArg { return .string(value.__text) }
func __tsStringOf(_ s: NSString) -> String { return s.__text }
