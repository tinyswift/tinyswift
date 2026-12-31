// swift-flags: -enable-bare-slash-regex
// Patterns that `~=` decides: own operators, regexes, ranges in variables.
struct Even {}
// (Swift leaves it to programs whether all of the text has to match.)
func ~= (r: Regex<Substring>, s: String) -> Bool { s.wholeMatch(of: r) != nil }
func ~= (r: Regex<Substring>, s: Substring) -> Bool { s.wholeMatch(of: r) != nil }
func ~= (p: Even, n: Int) -> Bool { n % 2 == 0 }
func describe(_ n: Int) -> String {
    switch n {
    case Even() where n > 10: return "big even"
    case Even(), 7: return "even or seven"
    case 1...5: return "small"
    default: return "other"
    }
}
print([12, 4, 7, 3, 9].map(describe))
let digits = /\d+/
for t in [("a", 1), ("12", 1), ("12", 2)] {
    switch t {
    case (digits, 1): print("first")
    case (/\w/, let n): print("letter", n)
    default: print("no")
    }
}
if case /x+/ = "xx", case digits = "5" { print("both") }
func cls(_ u: Unicode.Scalar) -> String {
    switch u {
    case "a"..."z", "A"..."Z": return "letter"
    case "0"..<"9": return "digit"
    default: return "?"
    }
}
print("aZ39!".unicodeScalars.map { cls($0) })
let range = 1...3
switch 2 { case range: print("in"); default: print("out") }
switch "12"[...] { case digits: print("sub"); default: print("no") }
print(digits ~= "5", digits ~= "x")
