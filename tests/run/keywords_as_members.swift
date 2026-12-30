// Keywords after a dot are names.
enum Kw { case `default`, `in`, `class`(Int) }
func show(_ k: Kw) -> String {
    switch k {
    case .default: return "default"
    case .in: return "in"
    case .class(let n): return "class \(n)"
    }
}
print(show(.default), show(.in), show(.class(3)), show(Kw.default))
