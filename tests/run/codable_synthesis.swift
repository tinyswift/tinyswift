// What the compiler writes for `Codable`.
import Foundation
enum E: Codable { case a(Int, x: String?), b, `default`(E2) }
enum E2: Int, Codable { case one = 1, two }
struct G<T: Codable>: Codable { var v: T; let id = 7; var o: [T]? }
class C: Codable { var a = 1; var b: String?; init() {} }
final class D: C { var extra = 3 }
struct K: Codable { var x: Int; var y = 2; var z: Double
    enum CodingKeys: String, CodingKey { case x = "ex", z } }
struct Opt: OptionSet, Codable { let rawValue: Int }
struct Half: Encodable { var a: Int; enum CodingKeys: CodingKey { case a }; func encode(to e: any Encoder) throws { var c = e.container(keyedBy: CodingKeys.self); try c.encode(a + 1, forKey: .a) } }
struct Pair<A, B> { var a: A; var b: B }
extension Pair: Codable where A: Codable, B: Codable {}
let enc = JSONEncoder(); enc.outputFormatting = [.sortedKeys]
func trip<T: Codable>(_ v: T, shown: Bool = true) throws {
    let d = try enc.encode(v)
    print(String(data: d, encoding: .utf8)!)
    let b = try JSONDecoder().decode(T.self, from: d)
    if shown {
        print(b)
    } else {
        print(String(data: try enc.encode(b), encoding: .utf8)!)
    }
}
try trip([E.a(1, x: nil), .a(2, x: "q"), .b, .default(.two)], shown: false)
try trip(G(v: 1.5, o: [2.0]))
try trip(G(v: "s", o: nil))
let c = C(); c.b = "z"
let d = try enc.encode(c); print(String(data: d, encoding: .utf8)!)
let c2 = try JSONDecoder().decode(C.self, from: d); print(c2.a, c2.b ?? "-")
try trip(K(x: 1, z: 2.5))
try trip(Opt(rawValue: 5))
try trip(Pair(a: 1, b: ["x": [true]]))
print(String(data: try enc.encode(Half(a: 1)), encoding: .utf8)!)
print(K.CodingKeys.x, K.CodingKeys(stringValue: "ex")!.stringValue)
