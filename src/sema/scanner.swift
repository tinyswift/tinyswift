// Foundation's `Scanner`, which reads a text piece by piece.
final class Scanner: @unchecked Sendable {
    let string: String
    let __all: [Character]
    var __at = 0
    var charactersToBeSkipped: CharacterSet? = CharacterSet.whitespacesAndNewlines
    var caseSensitive = false
    init(string: String) {
        self.string = string
        __all = Array(string)
    }
    var currentIndex: __StringIndex {
        get { return string.index(string.startIndex, offsetBy: __at) }
        set { __at = string.distance(from: string.startIndex, to: newValue) }
    }
    var isAtEnd: Bool { return __start() == __all.count }
    // Where the next piece begins, past what is skipped.
    func __start() -> Int {
        var i = __at
        if let skipped = charactersToBeSkipped {
            while i < __all.count && skipped.__has(__all[i]) {
                i += 1
            }
        }
        return i
    }
    func __took(_ from: Int, _ to: Int) -> String? {
        if to == from {
            return nil
        }
        __at = to
        return String(__all[from..<to])
    }
    func scanCharacter() -> Character? {
        let i = __start()
        if i == __all.count {
            return nil
        }
        __at = i + 1
        return __all[i]
    }
    func scanString(_ text: String) -> String? {
        let wanted = Array(text)
        let i = __start()
        if i + wanted.count > __all.count {
            return nil
        }
        for k in 0..<wanted.count {
            let (a, b) = (__all[i + k], wanted[k])
            if a != b && (caseSensitive || __Text_lowercased(String(a)) != __Text_lowercased(String(b))) {
                return nil
            }
        }
        return __took(i, i + wanted.count)
    }
    func scanCharacters(from set: CharacterSet) -> String? {
        let i = __start()
        var j = i
        while j < __all.count && set.__has(__all[j]) {
            j += 1
        }
        return __took(i, j)
    }
    func scanUpToCharacters(from set: CharacterSet) -> String? {
        let i = __start()
        var j = i
        while j < __all.count && !set.__has(__all[j]) {
            j += 1
        }
        return __took(i, j)
    }
    func scanUpToString(_ text: String) -> String? {
        if text.isEmpty {
            return nil
        }
        let i = __start()
        let saved = (__at, charactersToBeSkipped)
        charactersToBeSkipped = nil
        defer { charactersToBeSkipped = saved.1 }
        var j = i
        while j < __all.count {
            __at = j
            if scanString(text) != nil {
                break
            }
            j += 1
        }
        __at = saved.0
        return __took(i, j)
    }
    // The end of the digits from `i` on.
    func __digits(_ i: Int) -> Int {
        var j = i
        while j < __all.count && __all[j] >= "0" && __all[j] <= "9" {
            j += 1
        }
        return j
    }
    func __signed(_ i: Int) -> Int {
        return i < __all.count && (__all[i] == "-" || __all[i] == "+") ? i + 1 : i
    }
    enum NumberRepresentation {
        case decimal, hexadecimal
    }
    func scanUInt64(representation: NumberRepresentation = .decimal) -> UInt64? {
        let i = __start()
        if representation == .decimal {
            let end = __digits(i)
            return __took(i, end).map { UInt64($0) ?? UInt64.max }
        }
        var from = i
        if i + 1 < __all.count && __all[i] == "0" && (__all[i + 1] == "x" || __all[i + 1] == "X") {
            from = i + 2
        }
        var end = from
        while end < __all.count && __all[end].isHexDigit {
            end += 1
        }
        guard let digits = __took(from, end) else {
            return nil
        }
        var out: UInt64 = 0
        for c in digits {
            if out >> 60 != 0 {
                return UInt64.max
            }
            out = out << 4 | UInt64(c.hexDigitValue!)
        }
        return out
    }
    func scanInt(representation: NumberRepresentation = .decimal) -> Int? {
        if representation == .hexadecimal {
            return scanUInt64(representation: .hexadecimal).map { Int(clamping: $0) }
        }
        let i = __start()
        let from = __signed(i)
        let end = __digits(from)
        if end == from {
            return nil
        }
        __at = end
        // (Too large numbers are the nearest there is.)
        return Int(String(__all[i..<end])) ?? (__all[i] == "-" ? Int.min : Int.max)
    }
    func scanInt64(representation: NumberRepresentation = .decimal) -> Int64? {
        return scanInt(representation: representation).map { Int64($0) }
    }
    func scanInt32(representation: NumberRepresentation = .decimal) -> Int32? {
        return scanInt(representation: representation).map { Int32(clamping: $0) }
    }
    func scanDouble() -> Double? {
        let i = __start()
        let from = __signed(i)
        var end = __digits(from)
        var digits = end - from
        if end < __all.count && __all[end] == "." {
            let more = __digits(end + 1)
            digits += more - end - 1
            if digits > 0 {
                end = more
            }
        }
        if digits == 0 {
            return nil
        }
        if end < __all.count && (__all[end] == "e" || __all[end] == "E") {
            let first = __signed(end + 1)
            let last = __digits(first)
            if last > first {
                end = last
            }
        }
        var text = String(__all[i..<end])
        if text.hasSuffix(".") {
            text += "0"
        }
        __at = end
        return Double(text)
    }
    func scanFloat() -> Float? { return scanDouble().map { Float($0) } }
}
