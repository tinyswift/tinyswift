// `split` of strings and parts of them, at any character.
func show(_ parts: [Substring]) { print(parts.map { "<\($0)>" }.joined(), parts.count) }
let line = "a,b,,ccc,"
show(line.split(separator: ","))
show(line.split(separator: ",", omittingEmptySubsequences: false))
show(line.split(separator: ",", maxSplits: 2))
show(line.split(separator: ",", maxSplits: 2, omittingEmptySubsequences: false))
show(line.split(separator: ",", maxSplits: 0))
show(line.split(separator: ";", omittingEmptySubsequences: false))
show("".split(separator: ","))
show("".split(separator: ",", omittingEmptySubsequences: false))
show(",,".split(separator: ","))
let part = line.dropFirst(2).dropLast()
show(part.split(separator: ","))
show(part.split(separator: ",", omittingEmptySubsequences: false))
show(part.dropLast(4).split(separator: ",", omittingEmptySubsequences: false))
// Characters of several scalars.
let flags = "🇮🇳é🇫🇷é,é\u{301}é"
show(flags.split(separator: "é"))
show(flags.split(separator: "🇫🇷"))
show("e\u{301}xe,x".split(separator: "e"))
show("a\r\nb\nc".split(separator: "\n"))
show("a\r\nb\nc".split(separator: "\r\n"))
show("a,\u{301}b,c".split(separator: ","))
// A part that ends inside a character.
let cut = "x,y,\u{301}z"
show(cut[..<"x,y,".endIndex].split(separator: ",", omittingEmptySubsequences: false))
let long = String(repeating: "word and ", count: 5)
show(long.split(separator: " "))
show(long.split(separator: "d", maxSplits: 3))
show(long[long.index(long.startIndex, offsetBy: 3)...].split(separator: "a"))
