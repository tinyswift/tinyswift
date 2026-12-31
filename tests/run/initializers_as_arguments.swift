// Initializers and other functions of types as arguments, where the result
// of the function is not known before.
func applied<T, U>(_ x: T?, _ f: (T) -> U?) -> U? {
    guard let x else { return nil }
    return f(x)
}
struct Name {
    let text: String
    init(_ text: String) { self.text = text }
    static func loud(_ s: String) -> Name { Name(s.uppercased()) }
}
let s: String? = "12"
print(s.flatMap(Int.init) ?? -1, applied(s, Int.init) ?? -1, applied("x", Double.init) ?? -1)
let u: Double? = 2.5
print(u.map(Int.init) ?? 0, s.map(Name.init)?.text ?? "none", s.map(Name.loud)?.text ?? "none")
let rows = [["age": "3"], ["name": "x"], ["age": "y"]]
print(rows.compactMap { $0["age"].flatMap(Int.init) })
