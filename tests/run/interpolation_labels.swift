// Interpolations with labels, of closures and optionals, in all places.
import Foundation
struct Text: ExpressibleByStringInterpolation {
    var s: String
    struct StringInterpolation: StringInterpolationProtocol {
        var s = ""
        init(literalCapacity: Int, interpolationCount: Int) {}
        mutating func appendLiteral(_ literal: String) { s += literal }
        mutating func appendInterpolation(_ x: Int) { s += "\(x)" }
        mutating func appendInterpolation(up x: String) { s += x.uppercased() }
        mutating func appendInterpolation(if c: Bool, _ x: @autoclosure () -> String) { if c { s += x() } }
        mutating func appendInterpolation<S: Sequence>(all xs: S, by f: (S.Element) -> String) { for x in xs { s += f(x) + ";" } }
    }
    init(stringLiteral value: String) { s = value }
    init(stringInterpolation i: StringInterpolation) { s = i.s }
}
let q = "a \(up: "b\(1 + 1)") \(if: true, "yes") \(if: false, "no") \(all: [1, 2, 3], by: { "<\($0)>" })" as Text
print(q.s)
struct Point { var x = 1.0, y = 2.5 }
extension DefaultStringInterpolation {
    mutating func appendInterpolation(_ p: Point) { appendInterpolation("(\(p.x), \(p.y))") }
    mutating func appendInterpolation(_ v: Double, places: Int) { appendLiteral(String(format: "%.\(places)f", v)) }
    mutating func appendInterpolation<T>(maybe v: T?) { if let v { appendInterpolation(v) } else { appendLiteral("-") } }
}
print("p \(Point()) \(3.14159, places: 2) \(maybe: 4)", "again \(Point())")
let name: String? = nil
print("Hello, \(name ?? "you"), \(name, default: "nobody")")
var note = ""
print("to \(Point())", to: &note)
print(note, terminator: "")
class C { var p = Point(); func show() -> String { "c \(p) \(p.x, places: 1)" } }
print(C().show())
print([1, 2].map { "\(Double($0), places: 1)" })
let lines = """
    one \(Point())
    two \(2.0, places: 3)
    """
print(lines)
