// Types that texts can be made of and that can be made of texts.
struct Version: LosslessStringConvertible, Equatable {
    let parts: [Int]
    init?(_ text: String) {
        let all = text.split(separator: ".").map { Int($0) }
        if all.isEmpty || all.contains(nil) { return nil }
        parts = all.map { $0! }
    }
    var description: String { parts.map(String.init).joined(separator: ".") }
}
func parsed<T: LosslessStringConvertible>(_ texts: [String], as type: T.Type) -> [T] { texts.compactMap { T($0) } }
print(parsed(["1.2", "x", "3"], as: Version.self))
print(parsed(["a"], as: String.self))
print(parsed(["1", "x", "3"], as: Int.self), parsed(["1.5", "x"], as: Double.self), parsed(["true", "x"], as: Bool.self))
let v = Version("1.2")!
print(String(v), Version(v.description) == v)
