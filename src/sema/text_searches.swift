// Foundation's searches for characters of a set, and for the words, lines
// and characters of a string.
func __String_rangeOfCharacter(
    _ s: String, from set: CharacterSet, options: __CompareOptions = [], range: Range<String.Index>? = nil
) -> Range<String.Index>? {
    let low = range?.lowerBound._offset ?? 0
    let high = range?.upperBound._offset ?? _tsStrCount(s)
    var found: Range<String.Index>? = nil
    var at = 0
    for c in s.unicodeScalars {
        let end = at + (c.value < 0x80 ? 1 : c.value < 0x800 ? 2 : c.value < 0x10000 ? 3 : 4)
        if at >= low && end <= high && set.contains(c) {
            found = __StringIndex(_offset: at)..<__StringIndex(_offset: end)
            if !options.contains(.backwards) {
                return found
            }
        }
        at = end
    }
    return found
}
struct __EnumerationOptions: OptionSet, Sendable {
    let rawValue: UInt
    init(rawValue: UInt) { self.rawValue = rawValue }
    static let byLines = __EnumerationOptions(rawValue: 0)
    static let byParagraphs = __EnumerationOptions(rawValue: 1)
    static let byComposedCharacterSequences = __EnumerationOptions(rawValue: 2)
    static let byWords = __EnumerationOptions(rawValue: 3)
    static let reverse = __EnumerationOptions(rawValue: 256)
    static let substringNotRequired = __EnumerationOptions(rawValue: 512)
    static let localized = __EnumerationOptions(rawValue: 1024)
}
func __String_enumerateSubstrings<R: RangeExpression>(
    _ s: String, in range: R, options: __EnumerationOptions = [],
    _ body: @escaping (String?, Range<String.Index>, Range<String.Index>, inout Bool) -> Void
) where R.Bound == String.Index {
    let all = range.relative(to: s)
    let kind = options.rawValue & 3
    // What is given, and with what follows it.
    var found: [(Range<String.Index>, Range<String.Index>)] = []
    var i = all.lowerBound
    while i < all.upperBound {
        let start = i
        if kind == 2 {
            i = s.index(after: i)
            found.append((start..<i, start..<i))
        } else if kind == 3 {
            while i < all.upperBound && __tsInWord(s, i, all) {
                i = s.index(after: i)
            }
            let end = i
            while i < all.upperBound && !__tsInWord(s, i, all) {
                i = s.index(after: i)
            }
            if start < end {
                found.append((start..<end, start..<i))
            }
        } else {
            while i < all.upperBound && !s[i].isNewline {
                i = s.index(after: i)
            }
            let end = i
            if i < all.upperBound {
                i = s.index(after: i)
            }
            found.append((start..<end, start..<i))
        }
    }
    if options.contains(.reverse) {
        found.reverse()
    }
    var stop = false
    for (part, whole) in found {
        body(options.contains(.substringNotRequired) ? nil : String(s[part]), part, whole, &stop)
        if stop {
            return
        }
    }
}
// Letters and digits, and what joins two of them: `don't`, `3.5`.
func __tsInWord(_ s: String, _ i: String.Index, _ all: Range<String.Index>) -> Bool {
    let c = s[i]
    if c.isLetter || c.isNumber || c == "_" {
        return true
    }
    if c != "'" && c != "’" && c != "." && c != "," {
        return false
    }
    let next = s.index(after: i)
    if i == all.lowerBound || next >= all.upperBound {
        return false
    }
    let (a, b) = (s[s.index(before: i)], s[next])
    return a.isLetter && b.isLetter && c != "," || a.isNumber && b.isNumber && c != "’"
}
