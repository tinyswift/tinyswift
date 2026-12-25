// String.Index: startIndex/endIndex, index(after:/before:/_:offsetBy:),
// distance, firstIndex/lastIndex, subscripts and index ranges; also
// Foundation capitalized, Optional map/flatMap and ranges of Double as
// type annotations.

import Foundation

let s = "Hello, world"
let comma = s.firstIndex(of: ",")!
print(s.distance(from: s.startIndex, to: comma), s[comma], s[s.startIndex])
print(s.prefix(upTo: comma), s.suffix(from: s.index(after: comma)))
let i = s.index(s.startIndex, offsetBy: 7)
print(s[i], s[s.index(before: s.endIndex)])
print(s.index(s.startIndex, offsetBy: 50, limitedBy: s.endIndex) == nil)
let w: String.Index = s.firstIndex(where: { $0 == "w" })!
print(s[w...], s[..<comma], s[s.startIndex..<i], s[comma...i])
print(s.lastIndex(of: "o").map { s.distance(from: s.startIndex, to: $0) }!, comma < i)
let r: ClosedRange<Double> = 0.0...1.0
let h: Range<Double> = 0.0..<0.5
print(r.contains(1.0), h.contains(0.5))
let title = "the QUICK brown\tfox"
print(title.capitalized)
let n: Int? = 3
let none: Int? = nil
print(n.map { $0 * 2 }!, none.map { $0 * 2 } == nil, Int("5").flatMap { $0 > 3 ? $0 : nil }!)
