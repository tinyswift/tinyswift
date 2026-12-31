// `StringInterpolation` of a program's own types, and more ways to interpolate
// into a `String`.
struct Log: ExpressibleByStringInterpolation, CustomStringConvertible {
    struct StringInterpolation: StringInterpolationProtocol {
        var parts: [String] = []
        init(literalCapacity: Int, interpolationCount: Int) { parts.append("[\(literalCapacity),\(interpolationCount)]") }
        mutating func appendLiteral(_ literal: String) { parts.append("L:" + literal) }
        mutating func appendInterpolation(_ x: Int) { parts.append("I:\(x)") }
        mutating func appendInterpolation(secret x: String) { parts.append("***") }
        mutating func appendInterpolation<T: CustomStringConvertible>(_ x: T, width: Int = 4) {
            parts.append("D:\(x.description)/\(width)")
        }
    }
    let description: String
    init(stringLiteral value: String) { description = "lit " + value }
    init(stringInterpolation i: StringInterpolation) { description = i.parts.joined(separator: "|") }
}
func note(_ m: Log) { print(m) }
note("plain")
let user = "bob"
note("user \(secret: user) age \(42) x \(2.5, width: 2) \(true)")
let l: Log = "\(1)\(2)"
print(l)
struct P { var x = 1 }
extension String.StringInterpolation {
    mutating func appendInterpolation(_ p: P) { appendLiteral("P<\(p.x)>") }
    mutating func appendInterpolation(hex v: Int) { appendInterpolation(String(v, radix: 16)) }
    mutating func appendInterpolation(_ xs: Int..., sep: String) {
        appendInterpolation(xs.map { "\($0)" }.joined(separator: sep))
    }
}
print("v: \(P()) and \(hex: 255), \(3) \("s") \(1, 2, 3, sep: "-")")
let s = "a\(P())b"
print(s, s.count)
var o: Int? = nil
print("got \(o, default: "none")")
o = 4
print("got \(o, default: "none")")
var d = DefaultStringInterpolation(literalCapacity: 0, interpolationCount: 0)
d.appendLiteral("hi ")
d.appendInterpolation([1, 2])
print(d.description)
struct Sql: ExpressibleByStringInterpolation {
    var text: String, args: [Int]
    struct StringInterpolation: StringInterpolationProtocol {
        var text = "", args: [Int] = []
        init(literalCapacity: Int, interpolationCount: Int) {}
        mutating func appendLiteral(_ literal: String) { text += literal }
        @discardableResult
        mutating func appendInterpolation(_ x: Int) -> Int { text += "$\(args.count + 1)"; args.append(x); return 1 }
        mutating func appendInterpolation(raw x: String) { text += x }
    }
    init(stringLiteral value: String) { text = value; args = [] }
    init(stringInterpolation i: StringInterpolation) { text = i.text; args = i.args }
}
func run(_ q: Sql) { print(q.text, q.args) }
run("select * from \(raw: "users") where id = \(7) and age > \(8 + 1)")
run("select 1")
