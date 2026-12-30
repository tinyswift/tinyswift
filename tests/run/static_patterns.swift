enum Dir {
    case up, down, left
}
extension Dir {
    static let best = Dir.left
}
func f(_ d: Dir?) -> String {
    switch d {
    case .up: return "u"
    case .down: return "d"
    case .left: return "l"
    case nil: return "-"
    }
}
print(f(.up), f(nil), f(.left))
func g(_ d: Dir) -> Int {
    switch d {
    case .best: return 1
    case .up: return 2
    default: return 3
    }
}
print(g(.left), g(.up), g(.down))
struct Code: Equatable {
    let n: Int
    static let ok = Code(n: 0)
    static var bad: Code { Code(n: 1) }
}
func h(_ c: Code) -> String {
    switch c {
    case .ok: return "ok"
    case Code.bad: return "bad"
    default: return "?"
    }
}
print(h(.ok), h(.bad), h(Code(n: 5)))
func k(_ p: (Dir?, Bool)) -> Int {
    switch p {
    case (.up, _): return 1
    case (.some, true): return 2
    case (.some, false): return 3
    case (nil, _): return 4
    }
}
print(k((.up, true)), k((.down, true)), k((.left, false)), k((nil, false)))
