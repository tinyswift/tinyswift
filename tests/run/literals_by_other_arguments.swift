// Literals that take their type from another argument of a generic function.
struct Tag: ExpressibleByStringLiteral, Equatable, CustomStringConvertible {
    let text: String
    init(stringLiteral value: String) { text = value }
    var description: String { "#\(text)" }
}
func same<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
func pick<T>(_ a: T, or b: T, _ first: Bool) -> T { first ? a : b }
let s = "abc"[...]
print(same("abc", s), same(s, "abd"), max("a", s), same("a", "abc".first!), same("x", Tag(stringLiteral: "x")))
print(pick("t", or: Tag(stringLiteral: "u"), true), pick("\(1)", or: s, true), pick(1, or: 2.5, true))
let t: Substring = pick("p", or: "q", false), c: Character = pick("p", or: "q", true), g: Tag = pick("a", or: "b", true)
print(t, c, g, type(of: t))
let unused = 1
_ = { print("never") }
_ = unused
let v = 6
print(v / 2, v / 2, v
        / 3)
