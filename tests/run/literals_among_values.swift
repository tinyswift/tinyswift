// Literals among values of a type that they can be.
struct Money: ExpressibleByIntegerLiteral, ExpressibleByFloatLiteral, CustomStringConvertible { var c: Int; init(integerLiteral v: Int) { c = v * 100 }; init(floatLiteral v: Double) { c = Int(v * 100) }; var description: String { "$\(c)" } }
struct Path: ExpressibleByStringLiteral, CustomStringConvertible { var s: String; init(stringLiteral v: String) { s = "/" + v }; var description: String { s } }
struct Bag: ExpressibleByArrayLiteral, CustomStringConvertible { var n: [Int]; init(arrayLiteral e: Int...) { n = e.sorted() }; var description: String { "Bag\(n)" } }
struct Conf: ExpressibleByDictionaryLiteral, CustomStringConvertible { var n: [(String, Int)]; init(dictionaryLiteral e: (String, Int)...) { n = e }; var description: String { n.map { "\($0.0):\($0.1)" }.joined() } }
let m: Money = 3, p: Path = "a", b: Bag = [2, 1], c: Conf = ["x": 1]
print([m, 4], [5, m, 1.5], [p, "b"], ["c", p])
print([b, [9, 8]], [[3, 1], b, []], [c, ["y": 2, "z": 3]], [["q": 0], c])
let maybe: Money? = nil
print([maybe, 7].map { $0?.c ?? -1 }, [7, maybe, nil].count)
print(["k": m, "l": 2].sorted { $0.key < $1.key }.map(\.value))
print([[1, nil, 3], [nil], []].count, [1, 2.5], [b.n, [4]], [Set([1]), [1, 1]].map(\.count))
