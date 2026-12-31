// Regular expressions, for programs with a literal of one or that name one of
// `REGEX_NAMES` (more.rs). A literal is `Regex<Output>(__pattern: "...",
// __flags: 0, __output: { ... })` (regex.rs, selfhost/regex.swift), where the
// closure makes the output of the texts of the groups.
protocol RegexComponent<RegexOutput> {
    associatedtype RegexOutput
    var regex: Regex<RegexOutput> { get }
    var __part: __RegexPart<RegexOutput> { get }
}
extension RegexComponent {
    var __part: __RegexPart<RegexOutput> { regex.__part }
}
// A regular expression that can be part of another one.
struct __RegexPart<Output>: RegexComponent {
    // What the groups are called; the first one is the whole.
    let names: [String]
    // The flags that it has, whatever those of what it is in, and those that
    // it does not have.
    var on = 0
    var off = 0
    let make: (Int) -> __RegexNode
    let output: (__RegexGroups) throws -> Output
    init(names: [String], make: @escaping (Int) -> __RegexNode, output: @escaping (__RegexGroups) throws -> Output) {
        self.names = names
        self.make = make
        self.output = output
    }
    init(pattern: String, flags: Int, output: @escaping (__RegexGroups) throws -> Output) throws {
        var reader = __RegexReader(pattern, flags)
        let node = try reader.tree()
        names = reader.names
        on = flags
        self.output = output
        make = { now in
            if now == flags {
                return node
            }
            var again = __RegexReader(pattern, now)
            return try! again.tree()
        }
    }
    var regex: Regex<Output> { Regex<Output>(__part: self) }
    var __part: __RegexPart<Output> { self }
    func with(_ flag: Int, _ isOn: Bool) -> __RegexPart<Output> {
        var part = self
        part.on = isOn ? on | flag : on & ~flag
        part.off = isOn ? off & ~flag : off | flag
        return part
    }
    // Its tree in one with these flags.
    func tree(_ flags: Int) -> __RegexNode {
        return make((flags & ~off) | on)
    }
}
struct Regex<Output>: RegexComponent {
    let __part: __RegexPart<Output>
    let __program: __RegexProgram
    struct Match {
        let range: Range<__StringIndex>
        let output: Output
        let __groups: __RegexGroups
    }
    init(__part: __RegexPart<Output>) {
        self.__part = __part
        __program = __RegexProgram(__part.names, __part.tree(0))
    }
    init(__pattern: String, __flags: Int, __output: @escaping (__RegexGroups) -> Output) {
        do {
            self.init(__part: try __RegexPart<Output>(pattern: __pattern, flags: __flags, output: __output))
        } catch {
            fatalError("Invalid regular expression /\(__pattern)/: \(error)")
        }
    }
    var regex: Regex<Output> { self }
    func __with(_ flag: Int, _ on: Bool) -> Regex<Output> {
        return Regex<Output>(__part: __part.with(flag, on))
    }
    func ignoresCase(_ ignoresCase: Bool = true) -> Regex<Output> {
        return __with(1, ignoresCase)
    }
    func dotMatchesNewlines(_ dotMatchesNewlines: Bool = true) -> Regex<Output> {
        return __with(2, dotMatchesNewlines)
    }
    func anchorsMatchLineEndings(_ matchLineEndings: Bool = true) -> Regex<Output> {
        return __with(4, matchLineEndings)
    }
    func asciiOnlyDigits(_ useASCII: Bool = true) -> Regex<Output> {
        return __with(16, useASCII)
    }
    func asciiOnlyWordCharacters(_ useASCII: Bool = true) -> Regex<Output> {
        return __with(32, useASCII)
    }
    func asciiOnlyWhitespace(_ useASCII: Bool = true) -> Regex<Output> {
        return __with(64, useASCII)
    }
    func __tried(_ text: Substring, _ way: Int) throws -> Regex<Output>.Match? {
        let subject = __RegexSubject(text)
        guard let found = try __program.find(subject, 0, way) else {
            return nil
        }
        return try __made(subject, found)
    }
    func __match(_ text: Substring, _ way: Int) -> Regex<Output>.Match? {
        do {
            return try __tried(text, way)
        } catch {
            return nil
        }
    }
    func __made(_ subject: __RegexSubject, _ slots: [Int]) throws -> Regex<Output>.Match {
        let groups = __RegexGroups(
            __subject: subject, __slots: slots, __names: __program.names, __named: __program.named, __first: 0)
        return Regex<Output>.Match(range: groups.range(0)!, output: try __part.output(groups), __groups: groups)
    }
    // Where it matches in `text`, one after the other.
    func __all(_ subject: __RegexSubject, _ most: Int = Int.max) -> [[Int]] {
        var out: [[Int]] = []
        var at = 0
        while out.count < most, let found = try? __program.find(subject, at, 0) {
            out.append(found)
            at = found[1]
            if found[0] == found[1] {
                if at == subject.bytes.count {
                    break
                }
                at = subject.after(at)
            }
        }
        return out
    }
    func firstMatch(in text: String) throws -> Regex<Output>.Match? {
        return try __tried(Substring(text), 0)
    }
    func firstMatch(in text: Substring) throws -> Regex<Output>.Match? {
        return try __tried(text, 0)
    }
    func wholeMatch(in text: String) throws -> Regex<Output>.Match? {
        return try __tried(Substring(text), 2)
    }
    func wholeMatch(in text: Substring) throws -> Regex<Output>.Match? {
        return try __tried(text, 2)
    }
    func prefixMatch(in text: String) throws -> Regex<Output>.Match? {
        return try __tried(Substring(text), 1)
    }
    func prefixMatch(in text: Substring) throws -> Regex<Output>.Match? {
        return try __tried(text, 1)
    }
}
extension Regex where Output == AnyRegexOutput {
    init(_ pattern: String) throws {
        self.init(
            __part: try __RegexPart<AnyRegexOutput>(
                pattern: pattern, flags: 0, output: { groups in AnyRegexOutput(__groups: groups) }))
    }
}
// What the groups of a match are, when only the running program knows.
struct AnyRegexOutput: RandomAccessCollection {
    let __groups: __RegexGroups
    struct Element {
        let range: Range<__StringIndex>?
        let substring: Substring?
        let name: String?
        var value: Any? {
            guard let text = substring else {
                return nil
            }
            return text
        }
    }
    var startIndex: Int { 0 }
    var endIndex: Int { __groups.__names.count }
    subscript(position: Int) -> AnyRegexOutput.Element {
        precondition(position >= 0 && position < endIndex, "Index out of range")
        let name = __groups.__names[position]
        return AnyRegexOutput.Element(
            range: __groups.range(position), substring: __groups[position], name: name.isEmpty ? nil : name)
    }
    subscript(name: String) -> AnyRegexOutput.Element? {
        guard let k = __groups.__names.firstIndex(of: name) else {
            return nil
        }
        return self[k]
    }
}
extension Regex.Match where Output == AnyRegexOutput {
    var count: Int { output.count }
    subscript(position: Int) -> AnyRegexOutput.Element { output[position] }
    subscript(name: String) -> AnyRegexOutput.Element? { output[name] }
}
struct __RegexError: Error, CustomStringConvertible {
    let description: String
}
// The text that is searched, with its UTF-8 bytes. Offsets count from its
// start.
struct __RegexSubject {
    let part: Substring
    let text: String
    let bytes: [UInt8]
    init(_ part: Substring) {
        self.part = part
        text = String(part)
        bytes = Array(text.utf8)
    }
    // Whether the character at `i` is one ASCII character.
    func isPlain(_ i: Int) -> Bool {
        return bytes[i] < 128 && bytes[i] != 13 && (i + 1 == bytes.count || bytes[i + 1] < 128)
    }
    func after(_ i: Int) -> Int {
        return isPlain(i) ? i + 1 : _tsGraphemeEnd(text, i)
    }
    func before(_ i: Int) -> Int {
        if i == 1 || (bytes[i - 1] < 128 && bytes[i - 1] != 10) {
            return i - 1
        }
        return _tsGraphemeStart(text, i)
    }
    func character(_ i: Int) -> Character {
        return _tsCharacterAt(text, i)
    }
    func slice(_ from: Int, _ to: Int) -> Substring {
        return Substring(__base: part.__base, __lo: part.__lo + from, __hi: part.__lo + to)
    }
    func range(_ from: Int, _ to: Int) -> Range<__StringIndex> {
        return __StringIndex(_offset: part.__lo + from)..<__StringIndex(_offset: part.__lo + to)
    }
}
// The groups of a match: where each starts and ends, or -1.
struct __RegexGroups {
    let __subject: __RegexSubject
    let __slots: [Int]
    let __names: [String]
    // The groups that references name.
    let __named: [Int: Int]
    // The group that is the first one here: in what is part of another
    // regular expression.
    let __first: Int
    subscript(k: Int) -> Substring? {
        let slot = 2 * (__first + k)
        if __slots[slot + 1] < 0 {
            return nil
        }
        return __subject.slice(__slots[slot], __slots[slot + 1])
    }
    func range(_ k: Int) -> Range<__StringIndex>? {
        let slot = 2 * (__first + k)
        if __slots[slot + 1] < 0 {
            return nil
        }
        return __subject.range(__slots[slot], __slots[slot + 1])
    }
    // The groups of a part, of which the group `k` is the whole.
    func inside(_ k: Int, _ names: [String]) -> __RegexGroups {
        return __RegexGroups(
            __subject: __subject, __slots: __slots, __names: names, __named: __named, __first: __first + k)
    }
}
// Characters: `[a-z\d]`. The kinds are those of `__RegexSet.isOf`.
final class __RegexSet {
    var kinds: [Int] = []
    var ranges: [Int] = []
    var characters: [Character] = []
    var inside: [__RegexSet] = []
    // 0: any of what it has; 1, 2, 3: in both of `inside`, only in the first,
    // in one of them.
    var way = 0
    var inverted = false
    var flags = 0
    // Which of the ASCII characters are in it.
    var ascii: [Bool] = []

    init(_ flags: Int) {
        self.flags = flags
    }
    func finish() {
        for i in 0..<128 {
            ascii.append(holds(Character(Unicode.Scalar(UInt8(i)))))
        }
    }
    func holds(_ c: Character) -> Bool {
        if has(c) {
            return !inverted
        }
        if flags & 1 != 0 {
            let low = Character(String(c).lowercased())
            if low != c && has(low) {
                return !inverted
            }
            let up = String(c).uppercased()
            if up.count == 1 && Character(up) != c && has(Character(up)) {
                return !inverted
            }
        }
        return inverted
    }
    func has(_ c: Character) -> Bool {
        if way != 0 {
            let a = inside[0].holds(c)
            let b = inside[1].holds(c)
            return way == 1 ? a && b : way == 2 ? a && !b : a != b
        }
        for k in kinds where __RegexSet.isOf(c, Swift.abs(k), flags) == (k > 0) {
            return true
        }
        if !ranges.isEmpty {
            var value = -1
            for u in c.unicodeScalars {
                if value >= 0 {
                    value = -1
                    break
                }
                value = Int(u.value)
            }
            var i = 0
            while i < ranges.count {
                if value >= ranges[i] && value <= ranges[i + 1] {
                    return true
                }
                i += 2
            }
        }
        for x in characters where x == c {
            return true
        }
        for s in inside where s.holds(c) {
            return true
        }
        return false
    }
    static func isOf(_ c: Character, _ kind: Int, _ flags: Int) -> Bool {
        switch kind {
        case 1: return c.isNumber && c.isWholeNumber && (flags & 16 == 0 || c.isASCII)
        case 2: return (c.isLetter || c.isNumber || c == "_") && (flags & 32 == 0 || c.isASCII)
        case 3: return c.isWhitespace && (flags & 64 == 0 || c.isASCII)
        case 4: return c == " " || c == "\t" || (c.isWhitespace && !c.isNewline)
        case 5: return c.isNewline
        case 6: return c.isLetter
        case 7: return c.isUppercase
        case 8: return c.isLowercase
        case 9: return c.isNumber
        case 10: return c.isPunctuation
        case 11: return c.isSymbol
        case 13: return c.isLetter || c.isNumber
        case 14: return c.isHexDigit
        case 15: return c.isASCII
        case 16: return c.isASCII && (c.asciiValue! < 32 || c.asciiValue! == 127)
        default: return true
        }
    }
}
// What a pattern says, as a tree. The kinds: 0 nothing; 1 the ASCII character
// `a`; 2 `text`; 3 any character; 4 `set`; 5 all of `parts`, one after the
// other; 6 one of `parts`; 7 `parts[0]` from `a` to `b` times (-1: any
// number), 8 the group `a`; 9 an assertion; 10 what the group `a` had; 11
// what follows is `parts[0]`; 12 it is not; 13 `parts[0]`, decided once; 14
// `parts[0]`, the groups of which count from `a`; 15 `parts[0]`, if `check`
// takes it; 16 what the group had that the reference `a` names; 17 what
// `custom` takes.
final class __RegexNode {
    let kind: Int
    var a = 0
    var b = 0
    // Of 7: 0 as many as possible, 1 as few, 2 as many, decided once.
    var way = 0
    var flags = 0
    var text: Character = " "
    var set: __RegexSet? = nil
    var parts: [__RegexNode] = []
    // Of 8: the reference that names the group, or 0.
    var name = 0
    var check: ((__RegexGroups) throws -> Bool)? = nil
    var custom: ((__RegexSubject, Int) throws -> Int?)? = nil
    init(_ kind: Int, _ parts: [__RegexNode] = []) {
        self.kind = kind
        self.parts = parts
    }
    // Whether it is one character, always.
    var isOne: Bool { kind >= 1 && kind <= 4 }
    var canBeEmpty: Bool {
        switch kind {
        case 1, 2, 3, 4: return false
        case 5: return parts.allSatisfy { $0.canBeEmpty }
        case 6: return parts.contains { $0.canBeEmpty }
        case 7: return a == 0 || parts[0].canBeEmpty
        case 8, 13, 14, 15: return parts[0].canBeEmpty
        default: return true
        }
    }
}
// Reads a pattern. The flags: 1 ignores case, 2 dots match newlines, 4 `^` and
// `$` match at lines, 8 spaces and comments do not count, 16, 32, 64 digits,
// words and spaces are ASCII.
struct __RegexReader {
    let pattern: [Character]
    var i = 0
    var flags: Int
    var names: [String] = [""]
    // The groups that `\k<name>` names, found at the end.
    var named: [(__RegexNode, String)] = []
    var most = 0
    init(_ pattern: String, _ flags: Int) {
        self.pattern = Array(pattern)
        self.flags = flags
    }
    func error(_ message: String) -> __RegexError {
        return __RegexError(description: message)
    }
    func peek(_ k: Int = 0) -> Character? {
        return i + k < pattern.count ? pattern[i + k] : nil
    }
    mutating func eat(_ text: String) -> Bool {
        var k = i
        for c in text {
            if k >= pattern.count || pattern[k] != c {
                return false
            }
            k += 1
        }
        i = k
        return true
    }
    mutating func tree() throws -> __RegexNode {
        let all = try alternatives()
        if i < pattern.count {
            throw error("closing ')' does not balance any groups openings")
        }
        for (node, name) in named {
            guard let k = names.firstIndex(of: name) else {
                throw error("group named '\(name)' does not exist")
            }
            node.a = k
        }
        if most >= names.count {
            throw error("invalid backreference; group \(most) does not exist")
        }
        return all
    }
    mutating func alternatives() throws -> __RegexNode {
        let before = flags
        var found = [try sequence()]
        while eat("|") {
            found.append(try sequence())
        }
        flags = before
        return found.count == 1 ? found[0] : __RegexNode(6, found)
    }
    // In extended patterns: over spaces and comments.
    mutating func skipSpaces() {
        while flags & 8 != 0, let c = peek() {
            if c.isWhitespace {
                i += 1
            } else if c == "#" {
                while let c = peek(), !c.isNewline {
                    i += 1
                }
            } else {
                break
            }
        }
    }
    mutating func sequence() throws -> __RegexNode {
        var parts: [__RegexNode] = []
        while true {
            skipSpaces()
            guard let c = peek(), c != "|" && c != ")" else {
                break
            }
            guard let part = try atom() else {
                continue
            }
            parts.append(try repeated(part))
        }
        return parts.count == 1 ? parts[0] : __RegexNode(5, parts)
    }
    mutating func number() -> Int? {
        var n: Int? = nil
        while let c = peek(), let d = c.wholeNumberValue, c.isASCII {
            n = (n ?? 0) * 10 + d
            i += 1
        }
        return n
    }
    // `{n}`, `{n,}`, `{,m}` or `{n,m}`, or nil.
    mutating func amount() -> (Int, Int)? {
        let start = i
        guard eat("{") else {
            return nil
        }
        let low = number()
        if eat("}") {
            if let n = low {
                return (n, n)
            }
        } else if eat(",") {
            let high = number()
            if eat("}") && (low != nil || high != nil) {
                return (low ?? 0, high ?? -1)
            }
        } else if let n = low, eat("...") {
            let high = number()
            if eat("}") {
                return (n, high ?? -1)
            }
        } else if let n = low, eat("..<"), let high = number(), eat("}") {
            return (n, high - 1)
        }
        i = start
        return nil
    }
    mutating func repeated(_ part: __RegexNode) throws -> __RegexNode {
        skipSpaces()
        var least = 0
        var most = -1
        if eat("*") {
            least = 0
        } else if eat("+") {
            least = 1
        } else if eat("?") {
            most = 1
        } else if let (n, m) = amount() {
            least = n
            most = m
            if m >= 0 && m < n {
                throw error("range lower bound '\(n)' must be less than or equal to upper bound '\(m)'")
            }
        } else {
            return part
        }
        if part.kind == 9 || part.kind == 11 || part.kind == 12 {
            throw error("expression is not quantifiable")
        }
        let node = __RegexNode(7, [part])
        node.a = least
        node.b = most
        node.way = eat("?") ? 1 : eat("+") ? 2 : 0
        return node
    }
    func literal(_ c: Character) -> __RegexNode {
        if let a = c.asciiValue, c != "\r\n" {
            let node = __RegexNode(1)
            node.a = Int(a)
            node.flags = flags
            return node
        }
        let node = __RegexNode(2)
        node.text = c
        node.flags = flags
        return node
    }
    func kind(_ k: Int) -> __RegexNode {
        let set = __RegexSet(flags & ~1)
        set.kinds.append(k)
        set.finish()
        let node = __RegexNode(4)
        node.set = set
        return node
    }
    func assertion(_ k: Int) -> __RegexNode {
        let node = __RegexNode(9)
        node.a = k
        return node
    }
    mutating func group(_ kind: Int) throws -> __RegexNode {
        let inside = try alternatives()
        guard eat(")") else {
            throw error("expected ')'")
        }
        return __RegexNode(kind, [inside])
    }
    mutating func capture(_ name: String) throws -> __RegexNode {
        if !name.isEmpty && names.contains(name) {
            throw error("group named '\(name)' already exists")
        }
        let k = names.count
        names.append(name)
        let node = try group(8)
        node.a = k
        return node
    }
    mutating func name(_ end: Character) throws -> String {
        var name = ""
        while let c = peek(), c != end {
            guard c.isLetter || c == "_" || (c.isNumber && !name.isEmpty) else {
                throw error("group name must only contain alphanumeric characters")
            }
            name.append(c)
            i += 1
        }
        guard eat(String(end)) else {
            throw error("expected '\(end)'")
        }
        if name.isEmpty {
            throw error("expected group name")
        }
        return name
    }
    // Nil for what only changes the flags, and comments.
    mutating func atom() throws -> __RegexNode? {
        let c = pattern[i]
        i += 1
        switch c {
        case "(":
            if !eat("?") {
                return try capture("")
            }
            if eat("#") {
                while let c = peek(), c != ")" {
                    i += 1
                }
                guard eat(")") else {
                    throw error("expected ')'")
                }
                return nil
            }
            if eat(":") {
                return try group(5)
            }
            if eat("=") {
                return try group(11)
            }
            if eat("!") {
                return try group(12)
            }
            if eat(">") {
                return try group(13)
            }
            if eat("<=") || eat("<!") {
                throw error("lookbehind is not currently supported")
            }
            if eat("P<") || eat("<") {
                return try capture(try name(">"))
            }
            if eat("'") {
                return try capture(try name("'"))
            }
            return try options()
        case "[":
            let node = __RegexNode(4)
            let set = try characters()
            set.finish()
            node.set = set
            return node
        case ".":
            let node = __RegexNode(3)
            node.flags = flags
            return node
        case "^": return assertion(flags & 4 != 0 ? 3 : 1)
        case "$": return assertion(flags & 4 != 0 ? 4 : 2)
        case "*", "+", "?":
            throw error("quantifier '\(c)' must appear after expression")
        case "\\":
            return try escape()
        default:
            return literal(c)
        }
    }
    // `(?i)`, `(?i-m)` and `(?i: ... )`
    mutating func options() throws -> __RegexNode? {
        let before = flags
        var on = true
        if eat("^") {
            flags = 0
        }
        while let c = peek() {
            i += 1
            var flag = 0
            switch c {
            case ")":
                return nil
            case ":":
                let node = try group(5)
                flags = before
                return node
            case "-":
                on = false
                continue
            case "i": flag = 1
            case "s": flag = 2
            case "m": flag = 4
            case "x": flag = 8
            case "D": flag = 16
            case "W": flag = 32
            case "S": flag = 64
            case "P": flag = 112
            case "n", "w", "u", "X", "b":
                throw error("matching option '\(c)' is not supported")
            default:
                throw error("unknown group kind '(?\(c)'")
            }
            flags = on ? flags | flag : flags & ~flag
        }
        throw error("expected ')'")
    }
    mutating func hex(_ most: Int) throws -> Character {
        var n: UInt32 = 0
        var digits = 0
        while digits < most, let d = peek()?.hexDigitValue {
            n = n * 16 + UInt32(d)
            digits += 1
            i += 1
        }
        guard digits > 0, let u = Unicode.Scalar(n) else {
            throw error("expected hexadecimal digits")
        }
        return Character(u)
    }
    // The character that the escape `c` stands for, or nil.
    mutating func escapedCharacter(_ c: Character) throws -> Character? {
        switch c {
        case "n": return "\n"
        case "t": return "\t"
        case "r": return "\r"
        case "f": return Character(Unicode.Scalar(UInt8(12)))
        case "a": return Character(Unicode.Scalar(UInt8(7)))
        case "e": return Character(Unicode.Scalar(UInt8(27)))
        case "0": return "\0"
        case "x", "u", "U":
            if eat("{") {
                let out = try hex(8)
                guard eat("}") else {
                    throw error("expected '}'")
                }
                return out
            }
            return try hex(c == "x" ? 2 : c == "u" ? 4 : 8)
        default:
            return c.isLetter || c.isNumber ? nil : c
        }
    }
    // The kind of characters that the escape `c` stands for, or 0.
    mutating func escapedKind(_ c: Character) throws -> Int {
        switch c {
        case "d": return 1
        case "D": return -1
        case "w": return 2
        case "W": return -2
        case "s": return 3
        case "S": return -3
        case "h": return 4
        case "H": return -4
        case "v", "R": return 5
        case "V", "N": return -5
        case "p", "P":
            guard eat("{") else {
                throw error("expected '{'")
            }
            let not = eat("^")
            var name = ""
            while let c = peek(), c != "}" {
                if c.isLetter {
                    name += c.lowercased()
                } else if c == "=" {
                    name = ""
                }
                i += 1
            }
            guard eat("}") else {
                throw error("expected '}'")
            }
            let k = try property(name)
            return not == (c == "P") ? k : -k
        default: return 0
        }
    }
    func property(_ name: String) throws -> Int {
        switch name {
        case "l", "letter", "alphabetic", "alpha": return 6
        case "lu", "uppercaseletter", "uppercase", "upper": return 7
        case "ll", "lowercaseletter", "lowercase", "lower": return 8
        case "n", "number": return 9
        case "nd", "decimalnumber", "digit": return 1
        case "p", "punctuation", "punct": return 10
        case "s", "symbol": return 11
        case "z", "separator", "whitespace", "space", "zs": return 3
        case "any": return 12
        case "ascii": return 15
        case "alnum": return 13
        case "xdigit", "hexdigit", "asciihexdigit": return 14
        case "blank": return 4
        case "cntrl", "cc", "control": return 16
        case "word": return 2
        default: throw error("character property '\(name)' is not supported")
        }
    }
    mutating func escape() throws -> __RegexNode? {
        guard let c = peek() else {
            throw error("expected escape sequence")
        }
        i += 1
        switch c {
        case "b": return assertion(5)
        case "B": return assertion(6)
        case "A": return assertion(1)
        case "z": return assertion(2)
        case "Z": return assertion(7)
        case "G": return assertion(8)
        case "X", "O":
            let node = __RegexNode(3)
            node.flags = 2
            return node
        case "Q":
            var parts: [__RegexNode] = []
            while !eat("\\E"), let c = peek() {
                parts.append(literal(c))
                i += 1
            }
            return __RegexNode(5, parts)
        case "k":
            let node = __RegexNode(10)
            node.flags = flags
            if eat("<") {
                named.append((node, try name(">")))
            } else if eat("'") {
                named.append((node, try name("'")))
            } else if eat("{") {
                named.append((node, try name("}")))
            } else {
                throw error("expected group name")
            }
            return node
        default:
            break
        }
        if c.isASCII, let d = c.wholeNumberValue, d > 0 {
            i -= 1
            let node = __RegexNode(10)
            node.a = number()!
            node.flags = flags
            most = Swift.max(most, node.a)
            return node
        }
        let k = try escapedKind(c)
        if k != 0 {
            return kind(k)
        }
        guard let x = try escapedCharacter(c) else {
            throw error("invalid escape sequence '\\\(c)'")
        }
        return literal(x)
    }
    // After `[`.
    mutating func characters() throws -> __RegexSet {
        let inverted = eat("^")
        var set = __RegexSet(flags)
        var isFirst = true
        var left: __RegexSet? = nil
        var way = 0
        func joined(_ a: __RegexSet?, _ way: Int, _ b: __RegexSet) -> __RegexSet {
            guard let a = a else {
                return b
            }
            let both = __RegexSet(0)
            both.way = way
            both.inside = [a, b]
            return both
        }
        while true {
            guard let c = peek() else {
                throw error("expected ']'")
            }
            i += 1
            if c == "]" && !isFirst {
                break
            }
            isFirst = false
            if flags & 8 != 0 && c.isWhitespace {
                continue
            }
            if c == "[" {
                if eat(":") {
                    let not = eat("^")
                    var name = ""
                    while let c = peek(), c.isLetter {
                        name.append(c)
                        i += 1
                    }
                    guard eat(":]") else {
                        throw error("expected ':]'")
                    }
                    let k = name == "graph" || name == "print" ? -16 : try property(name)
                    set.kinds.append(not ? -k : k)
                } else {
                    set.inside.append(try characters())
                }
                continue
            }
            let op = c == "&" && peek() == "&" ? 1 : c == "-" && peek() == "-" ? 2 : c == "~" && peek() == "~" ? 3 : 0
            if op != 0 {
                i += 1
                left = joined(left, way, set)
                way = op
                set = __RegexSet(flags)
                continue
            }
            var low = c
            if c == "\\" {
                guard let e = peek() else {
                    throw error("expected escape sequence")
                }
                i += 1
                let k = try escapedKind(e)
                if k != 0 {
                    set.kinds.append(k)
                    continue
                }
                if e == "b" {
                    low = Character(Unicode.Scalar(UInt8(8)))
                } else if let x = try escapedCharacter(e) {
                    low = x
                } else {
                    throw error("invalid escape sequence '\\\(e)'")
                }
            }
            if peek() == "-", let next = peek(1), next != "]" && next != "-" {
                i += 2
                var high = next
                if next == "\\", let e = peek() {
                    i += 1
                    guard let x = try escapedCharacter(e) else {
                        throw error("invalid bound for character class range")
                    }
                    high = x
                }
                guard let a = low.unicodeScalars.first?.value, let b = high.unicodeScalars.first?.value,
                    low.unicodeScalars.count == 1 && high.unicodeScalars.count == 1
                else {
                    throw error("invalid bound for character class range")
                }
                if b < a {
                    throw error("range lower bound '\(low)' must be less than or equal to upper bound '\(high)'")
                }
                set.ranges.append(Int(a))
                set.ranges.append(Int(b))
                continue
            }
            set.characters.append(low)
        }
        let out = joined(left, way, set)
        if !inverted {
            return out
        }
        let not = __RegexSet(0)
        not.inside = [out]
        not.inverted = true
        return not
    }
}
// A pattern as steps, three numbers each: what to do, `a` and `b`.
//  0: it matched
//  1: the ASCII character `a`       2: the character `texts[a]`
//  3: any character                 4: one of `sets[a]`
//     (`b`: 1 whatever the case, 2 newlines, too)
//  5: go on at `a`, or else at `b`  6: go on at `a`
//  7: put the place in slot `a`     8: the assertion `a`
//  9: what the group `a` had       10: stop unless the place moved from slot `a`
// 11: as many of the next step as possible, at least `a` and at most `b`
// 12: keep how many ways are left in slot `a`, and the place in the next one
// 13: forget the ways since slot `a` was set
// 14: like 13, and back to the place
// 15: like 13, and it did not match
// 16: the group from slot `b` is from the place in slot `a` to here
// 17: like 12, and go on at `b` if what follows does not match
// 18: ask `checks[a]`              19: what `customs[a]` takes
// 20: a reference that names no group
// (Slots 2k and 2k + 1 are the start and the end of the group k.)
final class __RegexProgram {
    var steps: [Int] = []
    var texts: [Character] = []
    var sets: [__RegexSet] = []
    let names: [String]
    var slots: Int
    // The ASCII character that a match starts with, or -1.
    var start = -1
    // The groups that references name, and where the program says that it
    // needs one of them.
    var named: [Int: Int] = [:]
    var references: [Int] = []
    var checks: [(__RegexGroups) throws -> Bool] = []
    var customs: [(__RegexSubject, Int) throws -> Int?] = []
    // What the numbers of the groups count from.
    var first = 0
    init(_ names: [String], _ node: __RegexNode) {
        self.names = names
        slots = names.count * 2
        compile(node)
        emit(0)
        for at in references {
            // (A part can name what another one captures.)
            guard let k = named[steps[at + 1]] else {
                steps[at] = 20
                continue
            }
            steps[at + 1] = k
        }
        finish()
    }
    var next: Int { steps.count }
    func emit(_ step: Int, _ a: Int = 0, _ b: Int = 0) {
        steps.append(step)
        steps.append(a)
        steps.append(b)
    }
    func finish() {
        var at = 0
        while steps[at] == 7 {
            at += 3
        }
        if steps[at] == 11 && steps[at + 1] > 0 {
            at += 3
        }
        if steps[at] == 1 && steps[at + 2] == 0 {
            start = steps[at + 1]
        }
    }
    func once(_ part: __RegexNode, _ end: Int) {
        let slot = slots
        slots += 2
        emit(12, slot)
        compile(part)
        emit(end, slot)
    }
    func compile(_ node: __RegexNode) {
        let ignores = node.flags & 1
        switch node.kind {
        case 1: emit(1, node.a, ignores != 0 && Character(Unicode.Scalar(UInt8(node.a))).isLetter ? 1 : 0)
        case 2:
            texts.append(node.text)
            emit(2, texts.count - 1, ignores)
        case 3: emit(3, 0, node.flags & 2)
        case 4:
            sets.append(node.set!)
            emit(4, sets.count - 1)
        case 5:
            for p in node.parts {
                compile(p)
            }
        case 6:
            var ends: [Int] = []
            for (k, p) in node.parts.enumerated() {
                if k == node.parts.count - 1 {
                    compile(p)
                    break
                }
                let split = next
                emit(5, split + 3)
                compile(p)
                ends.append(next)
                emit(6)
                steps[split + 2] = next
            }
            for e in ends {
                steps[e + 1] = next
            }
        case 7: repeated(node)
        case 8:
            // (The start is known only at the end: a repeated group keeps
            // what it had until then.)
            let slot = slots
            slots += 1
            emit(7, slot)
            compile(node.parts[0])
            emit(16, slot, 2 * (first + node.a))
            if node.name != 0 {
                named[node.name] = first + node.a
            }
        case 9: emit(8, node.a)
        case 10: emit(9, first + node.a, ignores)
        case 11: once(node.parts[0], 14)
        case 12:
            let slot = slots
            slots += 2
            let split = next
            emit(17, slot)
            compile(node.parts[0])
            emit(15, slot)
            steps[split + 2] = next
        case 13: once(node.parts[0], 13)
        case 14:
            let before = first
            first += node.a
            compile(node.parts[0])
            first = before
        case 15:
            compile(node.parts[0])
            emit(18, checks.count, first)
            checks.append(node.check!)
        case 16:
            references.append(next)
            emit(9, node.a, ignores)
        case 17:
            emit(19, customs.count)
            customs.append(node.custom!)
        default: break
        }
    }
    func repeated(_ node: __RegexNode) {
        let part = node.parts[0]
        if node.way == 2 {
            let inside = __RegexNode(7, [part])
            inside.a = node.a
            inside.b = node.b
            once(inside, 13)
            return
        }
        if part.isOne && node.way == 0 {
            emit(11, node.a, node.b < 0 ? Int.max : node.b)
            compile(part)
            return
        }
        for _ in 0..<node.a {
            compile(part)
        }
        func split(_ inside: Int, _ out: Int, at: Int) {
            steps[at + 1] = node.way == 1 ? out : inside
            steps[at + 2] = node.way == 1 ? inside : out
        }
        if node.b < 0 {
            // L: 5 inside, out; 7 slot; part; 10 slot; 6 L
            let top = next
            emit(5)
            let slot = slots
            if part.canBeEmpty {
                slots += 1
                emit(7, slot)
            }
            compile(part)
            if part.canBeEmpty {
                emit(10, slot)
            }
            emit(6, top)
            split(top + 3, next, at: top)
            return
        }
        var splits: [Int] = []
        for _ in 0..<(node.b - node.a) {
            splits.append(next)
            emit(5)
            compile(part)
        }
        for s in splits {
            split(s + 3, next, at: s)
        }
    }
    // Where the character at `i` ends if the step `s` takes it, or -1.
    func taken(_ s: Int, _ x: __RegexSubject, _ i: Int) -> Int {
        if i >= x.bytes.count {
            return -1
        }
        let step = steps[s]
        let a = steps[s + 1]
        let b = steps[s + 2]
        if x.isPlain(i) {
            let c = Int(x.bytes[i])
            switch step {
            case 1:
                return c == a || (b != 0 && c ^ 32 == a) ? i + 1 : -1
            case 3:
                return b == 0 && c >= 10 && c <= 12 ? -1 : i + 1
            case 4:
                return sets[a].ascii[c] ? i + 1 : -1
            default:
                return -1
            }
        }
        let c = x.character(i)
        var isTaken = false
        switch step {
        case 1: isTaken = a == 13 && c == "\r"
        case 2: isTaken = c == texts[a] || (b != 0 && c.lowercased() == texts[a].lowercased())
        case 3: isTaken = b != 0 || !c.isNewline
        default: isTaken = sets[a].holds(c)
        }
        return isTaken ? _tsGraphemeEnd(x.text, i) : -1
    }
    func holds(_ assertion: Int, _ x: __RegexSubject, _ i: Int, _ from: Int) -> Bool {
        let n = x.bytes.count
        func isNewline(_ k: Int) -> Bool {
            return x.bytes[k] >= 10 && x.bytes[k] <= 13 || (x.bytes[k] >= 128 && x.character(k).isNewline)
        }
        switch assertion {
        case 1: return i == 0
        case 2: return i == n
        case 3: return i == 0 || isNewline(x.before(i))
        case 4: return i == n || isNewline(i)
        case 5: return isWordBoundary(x, i)
        case 6: return !isWordBoundary(x, i)
        case 7: return i == n || (isNewline(i) && x.after(i) == n)
        case 9: return true
        default: return i == from
        }
    }
    // 1 a letter, 2 a digit, 3 what joins words, 4 what joins letters, 5
    // digits, 6 both, 7 a space, 0 anything else.
    static func wordKind(_ x: __RegexSubject, _ i: Int) -> Int {
        let c = x.character(i)
        if c.isLetter {
            return 1
        }
        if c.isNumber {
            return 2
        }
        switch c {
        case "_": return 3
        case ":", "\u{B7}": return 4
        case ",", ";": return 5
        case ".", "'", "\u{2018}", "\u{2019}": return 6
        case " ": return 7
        default: return 0
        }
    }
    // Where Unicode's rules for words (UAX #29) end one.
    func isWordBoundary(_ x: __RegexSubject, _ i: Int) -> Bool {
        let n = x.bytes.count
        if n == 0 {
            return false
        }
        if i == 0 || i == n {
            return true
        }
        let p = x.before(i)
        let a = __RegexProgram.wordKind(x, p)
        let b = __RegexProgram.wordKind(x, i)
        if a >= 1 && a <= 3 && b >= 1 && b <= 3 || a == 7 && b == 7 {
            return false
        }
        // `a` and what follows `b`, or what is before `a` and `b`.
        func joins(_ x: Int, _ mid: Int, _ y: Int) -> Bool {
            return x == y && (x == 1 && (mid == 4 || mid == 6) || x == 2 && (mid == 5 || mid == 6))
        }
        let q = x.after(i)
        if q < n && joins(a, b, __RegexProgram.wordKind(x, q)) {
            return false
        }
        return !(p > 0 && joins(__RegexProgram.wordKind(x, x.before(p)), a, b))
    }
    // The slots of the first match from `at` on. (`way`: 1 only at `at`, 2
    // and up to the end.)
    func find(_ x: __RegexSubject, _ at: Int, _ way: Int) throws -> [Int]? {
        var i = at
        let n = x.bytes.count
        while true {
            if start >= 0 && way == 0 {
                while i < n && Int(x.bytes[i]) != start {
                    i += 1
                }
                if i == n {
                    return nil
                }
            }
            if let found = try run(x, i, way == 2, at) {
                return found
            }
            if way != 0 || i >= n {
                return nil
            }
            i = x.after(i)
        }
    }
    func run(_ x: __RegexSubject, _ from: Int, _ whole: Bool, _ first: Int) throws -> [Int]? {
        var slot = [Int](repeating: -1, count: slots)
        // The ways left to try, and what to put back, three numbers each: a
        // step, a place and the first of the places before it that will do,
        // too; or -1 - slot, what it had, 0.
        var ways: [Int] = []
        var s = 0
        var i = from
        let n = x.bytes.count
        func forget(_ count: Int) {
            // (What to put back stays.)
            var to = count
            var k = count
            while k < ways.count {
                if ways[k] < 0 {
                    ways[to] = ways[k]
                    ways[to + 1] = ways[k + 1]
                    ways[to + 2] = 0
                    to += 3
                }
                k += 3
            }
            ways.removeLast(ways.count - to)
        }
        func set(_ k: Int, _ to: Int) {
            ways.append(-1 - k)
            ways.append(slot[k])
            ways.append(0)
            slot[k] = to
        }
        while true {
            var failed = false
            let a = steps[s + 1]
            let b = steps[s + 2]
            switch steps[s] {
            case 0:
                if whole && i != n {
                    failed = true
                } else {
                    slot[0] = from
                    slot[1] = i
                    return slot
                }
            case 1, 2, 3, 4:
                i = taken(s, x, i)
                failed = i < 0
                s += 3
            case 5:
                ways.append(b)
                ways.append(i)
                ways.append(i)
                s = a
            case 6:
                s = a
            case 7:
                set(a, i)
                s += 3
            case 8:
                failed = !holds(a, x, i, first)
                s += 3
            case 9:
                let start = slot[2 * a]
                let end = slot[2 * a + 1]
                if end < 0 || i + end - start > n {
                    failed = true
                } else if b != 0 {
                    let had = String(x.slice(start, end)).lowercased()
                    failed = String(x.slice(i, i + end - start)).lowercased() != had
                } else {
                    for k in 0..<(end - start) where x.bytes[start + k] != x.bytes[i + k] {
                        failed = true
                        break
                    }
                }
                i += Swift.max(end - start, 0)
                s += 3
            case 10:
                // (A turn that took nothing ends the loop.)
                s = slot[a] == i ? s + 6 : s + 3
            case 11:
                var count = 0
                var least = i
                while count < b {
                    let e = taken(s + 3, x, i)
                    if e < 0 {
                        break
                    }
                    i = e
                    count += 1
                    if count == a {
                        least = i
                    }
                }
                failed = count < a
                s += 6
                if count > a {
                    ways.append(s)
                    ways.append(x.before(i))
                    ways.append(least)
                }
            case 12:
                set(a + 1, i)
                set(a, ways.count)
                s += 3
            case 13, 14:
                let place = slot[a + 1]
                forget(slot[a])
                if steps[s] == 14 {
                    i = place
                }
                s += 3
            case 15:
                forget(slot[a])
                failed = true
            case 16:
                set(b, slot[a])
                set(b + 1, i)
                s += 3
            case 18:
                let groups = __RegexGroups(
                    __subject: x, __slots: slot, __names: names, __named: named, __first: b)
                failed = try !checks[a](groups)
                s += 3
            case 19:
                i = try customs[a](x, i) ?? -1
                failed = i < 0
                s += 3
            case 20:
                fatalError("a reference is used that captures nothing")
            default:
                // 17: go on; and at `b` if that does not match.
                set(a, ways.count)
                ways.append(b)
                ways.append(i)
                ways.append(i)
                s += 3
            }
            if !failed {
                continue
            }
            // Back to the last way left.
            while true {
                guard let least = ways.popLast() else {
                    return nil
                }
                let place = ways.removeLast()
                let step = ways.removeLast()
                if step < 0 {
                    slot[-1 - step] = place
                    continue
                }
                s = step
                i = place
                if place > least {
                    ways.append(step)
                    ways.append(x.before(place))
                    ways.append(least)
                }
                break
            }
        }
    }
}
extension Substring {
    func firstMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(self, 0)
    }
    func wholeMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(self, 2)
    }
    func prefixMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(self, 1)
    }
    func matches<Output>(of r: Regex<Output>) -> [Regex<Output>.Match] {
        let subject = __RegexSubject(self)
        return r.__all(subject).compactMap { try? r.__made(subject, $0) }
    }
    func ranges<Output>(of r: Regex<Output>) -> [Range<__StringIndex>] {
        let subject = __RegexSubject(self)
        return r.__all(subject).map { subject.range($0[0], $0[1]) }
    }
    func firstRange<Output>(of r: Regex<Output>) -> Range<__StringIndex>? {
        return r.__match(self, 0)?.range
    }
    func contains<Output>(_ r: Regex<Output>) -> Bool {
        return r.__match(self, 0) != nil
    }
    func starts<Output>(with r: Regex<Output>) -> Bool {
        return r.__match(self, 1) != nil
    }
    func trimmingPrefix<Output>(_ r: Regex<Output>) -> Substring {
        guard let m = r.__match(self, 1) else {
            return self
        }
        return self[m.range.upperBound...]
    }
    func split<Output>(
        separator: Regex<Output>, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        let subject = __RegexSubject(self)
        var out: [Substring] = []
        var at = 0
        for m in separator.__all(subject) {
            if out.count == maxSplits {
                break
            }
            if m[0] > at || !omittingEmptySubsequences {
                out.append(subject.slice(at, m[0]))
            }
            at = m[1]
        }
        if at < subject.bytes.count || !omittingEmptySubsequences {
            out.append(subject.slice(at, subject.bytes.count))
        }
        return out
    }
    func __replacing<Output>(
        _ r: Regex<Output>, _ most: Int, _ new: (Regex<Output>.Match) throws -> String
    ) rethrows -> String {
        let subject = __RegexSubject(self)
        var out = ""
        var at = 0
        for m in r.__all(subject, most) {
            guard let made = try? r.__made(subject, m) else {
                break
            }
            out += String(subject.slice(at, m[0]))
            out += try new(made)
            at = m[1]
        }
        out += String(subject.slice(at, subject.bytes.count))
        return out
    }
    func replacing<Output>(_ r: Regex<Output>, with new: String, maxReplacements: Int = Int.max) -> Substring {
        return Substring(__replacing(r, maxReplacements) { _ in new })
    }
    func replacing<Output>(
        _ r: Regex<Output>, maxReplacements: Int = Int.max, with new: (Regex<Output>.Match) throws -> String
    ) rethrows -> Substring {
        return Substring(try __replacing(r, maxReplacements, new))
    }
}
extension String {
    func firstMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(Substring(self), 0)
    }
    func wholeMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(Substring(self), 2)
    }
    func prefixMatch<Output>(of r: Regex<Output>) -> Regex<Output>.Match? {
        return r.__match(Substring(self), 1)
    }
    func matches<Output>(of r: Regex<Output>) -> [Regex<Output>.Match] {
        return Substring(self).matches(of: r)
    }
    func ranges<Output>(of r: Regex<Output>) -> [Range<__StringIndex>] {
        return Substring(self).ranges(of: r)
    }
    func firstRange<Output>(of r: Regex<Output>) -> Range<__StringIndex>? {
        return r.__match(Substring(self), 0)?.range
    }
    func contains<Output>(_ r: Regex<Output>) -> Bool {
        return r.__match(Substring(self), 0) != nil
    }
    func starts<Output>(with r: Regex<Output>) -> Bool {
        return r.__match(Substring(self), 1) != nil
    }
    func trimmingPrefix<Output>(_ r: Regex<Output>) -> Substring {
        return Substring(self).trimmingPrefix(r)
    }
    mutating func trimPrefix<Output>(_ r: Regex<Output>) {
        self = String(Substring(self).trimmingPrefix(r))
    }
    func split<Output>(
        separator: Regex<Output>, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        return Substring(self).split(
            separator: separator, maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences)
    }
    func replacing<Output>(_ r: Regex<Output>, with new: String, maxReplacements: Int = Int.max) -> String {
        return Substring(self).__replacing(r, maxReplacements) { _ in new }
    }
    func replacing<Output>(
        _ r: Regex<Output>, maxReplacements: Int = Int.max, with new: (Regex<Output>.Match) throws -> String
    ) rethrows -> String {
        return try Substring(self).__replacing(r, maxReplacements, new)
    }
    mutating func replace<Output>(_ r: Regex<Output>, with new: String, maxReplacements: Int = Int.max) {
        self = Substring(self).__replacing(r, maxReplacements) { _ in new }
    }
    mutating func replace<Output>(
        _ r: Regex<Output>, maxReplacements: Int = Int.max, with new: (Regex<Output>.Match) throws -> String
    ) rethrows {
        self = try Substring(self).__replacing(r, maxReplacements, new)
    }
}
