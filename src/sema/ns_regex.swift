// Foundation's `NSRegularExpression`, with the expressions of `Regex`.
final class NSTextCheckingResult {
    let __ranges: [NSRange]
    let __names: [String: NSRange]
    init(_ ranges: [NSRange], _ names: [String: NSRange]) {
        __ranges = ranges
        __names = names
    }
    var range: NSRange { return __ranges[0] }
    var numberOfRanges: Int { return __ranges.count }
    func range(at i: Int) -> NSRange { return __ranges[i] }
    func range(withName name: String) -> NSRange { return __names[name] ?? NSRange(location: NSNotFound, length: 0) }
}
final class NSRegularExpression {
    struct Options: OptionSet, Sendable {
        let rawValue: UInt
        static let caseInsensitive = Options(rawValue: 1)
        static let dotMatchesLineSeparators = Options(rawValue: 8)
        static let anchorsMatchLines = Options(rawValue: 16)
    }
    struct MatchingOptions: OptionSet, Sendable {
        let rawValue: UInt
        static let anchored = MatchingOptions(rawValue: 4)
    }
    let pattern: String
    let options: Options
    let __regex: Regex<AnyRegexOutput>
    init(pattern: String, options: Options = []) throws {
        self.pattern = pattern
        self.options = options
        var r = try Regex(pattern)
        if options.contains(.caseInsensitive) { r = r.ignoresCase() }
        if options.contains(.dotMatchesLineSeparators) { r = r.dotMatchesNewlines() }
        if options.contains(.anchorsMatchLines) { r = r.anchorsMatchLineEndings() }
        __regex = r
    }
    var numberOfCaptureGroups: Int {
        let all = Array(pattern)
        var count = 0
        var inSet = false
        var i = 0
        while i < all.count {
            if all[i] == "\\" {
                i += 1
            } else if all[i] == "[" {
                inSet = true
            } else if all[i] == "]" {
                inSet = false
            } else if all[i] == "(" && !inSet {
                let next = String(all[(i + 1)...].prefix(3))
                if !next.hasPrefix("?") || (next.hasPrefix("?<") && next != "?<=" && next != "?<!") {
                    count += 1
                }
            }
            i += 1
        }
        return count
    }
    static func escapedPattern(for s: String) -> String {
        var out = ""
        for c in s {
            if "\\*?+[(){}^$|./".contains(c) && c != "/" { out += "\\" }
            out.append(c)
        }
        return out
    }
    func matches(in text: String, options: MatchingOptions = [], range: NSRange) -> [NSTextCheckingResult] {
        guard let part = __tsRangeIn(text, range) else { return [] }
        var out: [NSTextCheckingResult] = []
        // (Positions are counted on from the last ones.)
        var at = part.lowerBound
        var count = range.location
        func place(_ r: Range<String.Index>) -> NSRange {
            if r.lowerBound >= at {
                count += text[at..<r.lowerBound].utf16.count
                at = r.lowerBound
                return NSRange(location: count, length: text[r].utf16.count)
            }
            return NSRange(r, in: text)
        }
        for m in text[part].matches(of: __regex) {
            var ranges = [place(m.range)]
            var names: [String: NSRange] = [:]
            for i in 1..<max(1, m.output.count) {
                let r = m.output[i].range.map { NSRange($0, in: text) } ?? NSRange(location: NSNotFound, length: 0)
                ranges.append(r)
                if let n = m.output[i].name { names[n] = r }
            }
            out.append(NSTextCheckingResult(ranges, names))
        }
        return out
    }
    func firstMatch(in text: String, options: MatchingOptions = [], range: NSRange) -> NSTextCheckingResult? {
        return matches(in: text, options: options, range: range).first
    }
    func numberOfMatches(in text: String, options: MatchingOptions = [], range: NSRange) -> Int {
        return matches(in: text, options: options, range: range).count
    }
    func rangeOfFirstMatch(in text: String, options: MatchingOptions = [], range: NSRange) -> NSRange {
        return firstMatch(in: text, options: options, range: range)?.range ?? NSRange(location: NSNotFound, length: 0)
    }
    func stringByReplacingMatches(
        in text: String, options: MatchingOptions = [], range: NSRange, withTemplate template: String
    ) -> String {
        let s = NSString(string: text)
        var out = ""
        var at = 0
        for m in matches(in: text, options: options, range: range) {
            out += s.substring(with: NSRange(location: at, length: m.range.location - at))
            var escaped = false
            var chars = Array(template)[...]
            while let c = chars.popFirst() {
                if escaped {
                    out.append(c)
                    escaped = false
                } else if c == "\\" {
                    escaped = true
                } else if c == "$", let d = chars.first?.wholeNumberValue {
                    chars.removeFirst()
                    if d < m.numberOfRanges && m.range(at: d).location != NSNotFound {
                        out += s.substring(with: m.range(at: d))
                    }
                } else {
                    out.append(c)
                }
            }
            at = m.range.upperBound
        }
        return out + s.substring(from: at)
    }
}
