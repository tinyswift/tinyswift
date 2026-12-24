// split with maxSplits, omittingEmptySubsequences and whereSeparator.

let s = "a,b,,c,d"
print(s.split(separator: ",", maxSplits: 2))
print(s.split(separator: ",", omittingEmptySubsequences: false))
print(s.split(whereSeparator: { $0 == "," || $0 == "b" }))
print(s.split { $0 == "," })
print("".split(separator: ",", omittingEmptySubsequences: false), ",,".split(separator: ",", maxSplits: 1, omittingEmptySubsequences: false))
