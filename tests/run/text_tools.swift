import Foundation
// Text processing: CSV with quotes, templates, word wrap, Roman numerals, Caesar.
func csv(_ s: String) -> [[String]] { var rows: [[String]] = [[]], field = "", quoted = false; var it = s.makeIterator(), pending: Character? = nil
    while let c = pending ?? it.next() { pending = nil; switch (c, quoted) {
    case ("\"", true): if let n = it.next() { if n == "\"" { field.append(n) } else { quoted = false; pending = n } } else { quoted = false }
    case ("\"", false) where field.isEmpty: quoted = true
    case (",", false): rows[rows.endIndex - 1].append(field); field = ""
    case ("\n", false): rows[rows.endIndex - 1].append(field); field = ""; rows.append([])
    default: field.append(c) } }
    if !field.isEmpty || !(rows.last?.isEmpty ?? true) { rows[rows.count - 1].append(field) }; return rows.filter { !$0.isEmpty } }
let table = csv("name,note\n\"Smith, J\",\"said \"\"hi\"\"\"\nÉmile,\"two\nlines\"\n"); for r in table { print(r.count, r) }
extension String { func wrapped(_ w: Int) -> [Substring] { var out: [Substring] = [], start = startIndex, lastSpace: Index? = nil, i = startIndex
    while i < endIndex { if self[i] == " " { lastSpace = i }; if distance(from: start, to: i) == w, let s = lastSpace { out.append(self[start..<s]); start = index(after: s); lastSpace = nil }; formIndex(after: &i) }; out.append(self[start...]); return out }
    func filled(_ values: [String: CustomStringConvertible]) -> String { var out = self; for (k, v) in values { out = out.replacingOccurrences(of: "{\(k)}", with: v.description) }; return out }
    func caesar(_ n: Int) -> String { String(map { c in guard c.isASCII, c.isLetter, let a = c.asciiValue else { return c }; let base: UInt8 = c.isUppercase ? 65 : 97; return Character(UnicodeScalar((a - base + UInt8((n % 26 + 26) % 26)) % 26 + base)) }) } }
"the quick brown fox jumps over the lazy dog".wrapped(12).forEach { print("|\($0.padding(toLength: 12, withPad: ".", startingAt: 0))|") }
print("Dear {who}, you owe {sum}{cur}.".filled(["who": "Ann", "sum": 12.5, "cur": Character("€")])); print("Hello, World".caesar(3), "Hello, World".caesar(3).caesar(-3))
let numerals: KeyValuePairs = [1000: "M", 900: "CM", 500: "D", 400: "CD", 100: "C", 90: "XC", 50: "L", 40: "XL", 10: "X", 9: "IX", 5: "V", 4: "IV", 1: "I"]
func roman(_ n: Int) -> String { var n = n; return numerals.reduce(into: "") { s, p in while n >= p.key { s += p.value; n -= p.key } } }; print([1994, 2024, 49].map(roman))
let counts = "mississippi".reduce(into: [Character: Int]()) { $0[$1, default: 0] += 1 }.sorted { ($1.value, $0.key) < ($0.value, $1.key) }; print(counts.map { "\($0)\($1)" }.joined())
print(String("racecar".reversed()) == "racecar", "a-b_c d".split { "-_ ".contains($0) }.map(\.capitalized).joined())
