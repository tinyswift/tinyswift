// swift-flags: -enable-bare-slash-regex
import Foundation
// A small log analyser, a tokenizer and a template.
let log = """
2024-05-01T10:00:00Z [INFO] server: started on port 8080
2024-05-01T10:00:05Z [WARN] db: slow query (532ms)
2024-05-01T10:01:00Z [ERROR] api: request 7f3a failed with status 500
garbage
2024-05-01T10:02:10Z [ERROR] db: connection lost
"""
struct Entry { let time: Substring; let level: String; let source: String; let text: String }
let line = /(?<time>\S+) \[(?<level>[A-Z]+)\] (?<source>\w+): (?<text>.*)/
let entries = log.split(separator: "\n").compactMap { l -> Entry? in
    guard let m = l.wholeMatch(of: line)?.output else { return nil }
    return Entry(time: m.time, level: String(m.level), source: String(m.source), text: String(m.text))
}
print(entries.count, Dictionary(grouping: entries, by: \.level).mapValues(\.count).sorted { $0.key < $1.key }.map { "\($0.key)=\($0.value)" })
print(entries.compactMap { $0.text.firstMatch(of: /(\d+)ms|status (\d+)/) }.map { "\($0.1 ?? "-")/\($0.2 ?? "-")" })

enum Token: Equatable, CustomStringConvertible {
    case number(Double), name(String), op(Character)
    var description: String {
        switch self {
        case .number(let n): return "\(n)"
        case .name(let s): return s
        case .op(let c): return "'\(c)'"
        }
    }
}
func tokenize(_ s: String) throws -> [Token] {
    var out: [Token] = []
    var rest = s[...]
    while !rest.isEmpty {
        if let m = rest.prefixMatch(of: /\s+/) {
            rest = rest[m.range.upperBound...]
        } else if let m = rest.prefixMatch(of: /\d+(?:\.\d+)?/) {
            out.append(.number(Double(m.output)!))
            rest = rest[m.range.upperBound...]
        } else if let m = rest.prefixMatch(of: /[A-Za-z_]\w*/) {
            out.append(.name(String(m.0)))
            rest.removeSubrange(m.range)
        } else {
            out.append(.op(rest.removeFirst()))
        }
    }
    return out
}
print(try tokenize("x1 + 3.5*(y_2 - 10)"))
let values = ["name": "Ann", "n": "3"]
let page = "Hi {{ name }}, you have {{n}} new {{ things }}.".replacing(/\{\{\s*(\w+)\s*\}\}/) { m in values[String(m.1)] ?? "<\(m.1)?>" }
print(page)
let camel = "someLongName".replacing(/([a-z])([A-Z])/) { "\($0.1)_\($0.2)" }.lowercased()
print(camel, "snake_case_name".replacing(/_([a-z])/) { $0.output.1.uppercased() })
let patterns: [(String, Regex<Substring>)] = [("int", /[+\-]?\d+/), ("hex", /0x[0-9a-fA-F]+/), ("word", /\w+/)]
for s in ["-12", "0xFF", "abc", "?"] {
    print(s, patterns.first { s.wholeMatch(of: $0.1) != nil }?.0 ?? "none")
}
func isValid(_ email: String) -> Bool { email.wholeMatch(of: /[^@\s]+@[^@\s]+\.[a-z]+/) != nil }
print(["a@b.c", "a b@c.d", "x@y"].map(isValid))
let word = "sis"
let dynamic = try Regex("\\b\(word)\\w*")
print("sister said sis".matches(of: dynamic).map { String($0.output[0].substring!) })
print("sister".contains(try Regex("^s.s")), "a.b".contains("."), "aXbX".split(separator: "X"))
var parts = "k1=v1&k2=v2".matches(of: /(\w+)=(\w+)/).reduce(into: [String: String]()) { $0[String($1.1)] = String($1.2) }
print(parts.keys.sorted(), parts["k2"] ?? "")
