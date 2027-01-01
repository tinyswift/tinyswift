// Searches in strings with the option `.regularExpression`.
func __tsPatternRange(
    _ s: String, _ pattern: String, _ options: __CompareOptions, _ at: Int, _ end: Int
) -> Range<__StringIndex>? {
    guard var r = try? Regex(pattern) else { return nil }
    if options.contains(.caseInsensitive) { r = r.ignoresCase() }
    let part = s[__StringIndex(_offset: at)..<__StringIndex(_offset: end)]
    return options.contains(.anchored) ? part.prefixMatch(of: r)?.range : part.firstMatch(of: r)?.range
}
func __tsPatternReplaced(
    _ s: String, _ pattern: String, _ template: String, _ options: __CompareOptions, _ at: Int, _ end: Int
) -> String {
    let its: NSRegularExpression.Options = options.contains(.caseInsensitive) ? [.caseInsensitive] : []
    guard let r = try? NSRegularExpression(pattern: pattern, options: its) else { return s }
    let range = NSRange(__StringIndex(_offset: at)..<__StringIndex(_offset: end), in: s)
    return r.stringByReplacingMatches(in: s, range: range, withTemplate: template)
}
