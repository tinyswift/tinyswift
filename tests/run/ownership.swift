// Ownership stress test: strings through guard, while-let, repeat, switch,
// labeled breaks, enum and struct initializers, statics and nested functions.
struct Box {
    var label: String = "box"
    var tag: String
    static let shared = Box(tag: "s" + "hared")
    init(tag: String) { self.tag = tag + "!" }
    init(both: String) { self.init(tag: both); label = both }
}
enum Shape {
    case named(String, Int)
    case none
    init(n: Int) {
        if n > 0 { self = .named("n" + String(n), n) } else { self = .none }
    }
}
func find(_ xs: Int) -> String? {
    var acc = ""
    for i in 0..<xs {
        let piece = "p\(i)"
        acc += piece
        if i == 3 { return acc }
    }
    return nil
}
func g(_ k: Int) -> String {
    guard let f = find(k) else { return "none" }
    let t = k > 2 ? f + "x" : "y" + f
    return t
}
func loops() -> String {
    var r = ""
    var n = 0
    while let v = (n < 5 ? "v\(n)" : nil) {
        n += 1
        if n == 2 { continue }
        r += v
    }
    repeat {
        r += "."
    } while r.count < 20 + Int("a".count)
    var m = 0
    sw: while true {
        m += 1
        let label = "m\(m)"
        switch Shape(n: m) {
        case .named(let s, let k) where k > 3:
            r += s + label
            break sw
        case .named(let s, _):
            r += s
            if m == 2 { break }
            r += "_"
        case .none:
            break
        }
    }
    let (a, b) = ("a" + "1", "b" + "2")
    let o: String? = a
    r += (o?.uppercased() ?? "") + b
    func inner(_ s: String) -> String { s + s }
    return inner(r)
}
func run() {
    print(g(5), g(2), g(3))
    print(loops())
    let b = Box(both: "x" + "y")
    print(b, Box.shared.tag)
    var bs = Box(tag: "q")
    bs.tag = bs.tag + bs.label
    bs.label = bs.tag
    print(bs)
}
run()
run()
