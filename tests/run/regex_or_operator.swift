// swift-flags: -enable-bare-slash-regex
// `/^/` is an operator between two values and a regular expression elsewhere.
infix operator /^/ : AdditionPrecedence
func /^/ (lhs: Int, rhs: Int) -> Int { lhs * 10 + rhs }
func take(_ r: Regex<Substring>) -> Bool { "abc".contains(r) }
print(take(/^/), 3 /^/ 4, [1, 2].reduce(0, { $0 /^/ $1 }), [5, 6].reduce(0) { $0 /^/ $1 })
