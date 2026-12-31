// expect-error: 3:1: switch must be exhaustive
let n = 3
switch "a" {
case #/b/#: print(n)
}
func ~= (r: Regex<Substring>, s: String) -> Bool { s.wholeMatch(of: r) != nil }
