// `NSRegularExpression`, `NSString` and `NSRange`, which count in UTF-16.
import Foundation
let p = "/usr/local/lib/libfoo.1.so" as NSString
print(p.lastPathComponent, p.pathExtension, p.deletingLastPathComponent, p.length)
print(p.deletingPathExtension, p.appendingPathComponent("x"), p.pathComponents.count)
let text = "é ann@x.org, Bob@y.com 😀 eve@z.org"
let re = try NSRegularExpression(pattern: #"(?<user>[a-z]+)@([a-z]+)\.(?:org|com)"#, options: [.caseInsensitive])
let whole = NSRange(text.startIndex..., in: text)
print(whole.location, whole.length, re.numberOfMatches(in: text, range: whole), re.numberOfCaptureGroups)
for m in re.matches(in: text, options: [], range: whole) {
    let user = String(text[Range(m.range(at: 1), in: text)!])
    print(m.range.location, m.range.length, m.numberOfRanges, user, (text as NSString).substring(with: m.range(at: 2)))
    print(m.range(withName: "user") == m.range(at: 1))
}
print(re.stringByReplacingMatches(in: text, range: whole, withTemplate: "$2 at $1"))
print(NSRegularExpression.escapedPattern(for: "a.b*c"))
print(re.firstMatch(in: "none", range: NSRange(location: 0, length: 4)) == nil)
do { _ = try NSRegularExpression(pattern: "(") } catch { print("bad") }
let name = "Ann Lee" as NSString
let space = name.range(of: " ")
print(space.location, name.range(of: "x").location == NSNotFound, name.substring(to: space.location), name.substring(from: 4))
let back = name as String
print(back.count, NSRange(location: 1, length: 2) == NSMakeRange(1, 2))
let phrase = "a small text"
print(phrase.replacingCharacters(in: phrase.range(of: "small")!, with: "big"))
