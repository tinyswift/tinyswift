import Foundation
let s = "Hello, World"
if let r = s.range(of: "World") { print(s[r], s[r.lowerBound...], s[..<r.lowerBound], s.distance(from: s.startIndex, to: r.lowerBound)) }
print(s.range(of: "x") == nil); var t = s; if let r = t.range(of: "l") { t.replaceSubrange(r, with: "L"); t.removeSubrange(r) }; print(t)
print(s.range(of: "WORLD", options: .caseInsensitive) != nil, s.localizedCaseInsensitiveContains("hello"), s.caseInsensitiveCompare("hello, world") == .orderedSame)
